{- |
Module      : ExportTests
Description : Tests of reading all articles of a collection for an export

The tests compare the articles that 'allArticles' returns with the stored rows.
How the command writes them, and what a server can do meanwhile, is tested with the executable, in @ExecutableTests@ of the web suite.
-}
module ExportTests (exportTests) where

import BackupTests (contents, fill, withStored)
import Control.Concurrent (threadDelay)
import Control.Monad (forM_)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article (Article (..), ArticleState (..))
import Eselsohr.Store.SQLite.Backup (BackupError (..))
import Eselsohr.Store.SQLite.Check (CopyError (..))
import Eselsohr.Store.SQLite.Codec (StoredArticle (..), fromArticleRow)
import Eselsohr.Store.SQLite.Export
import Eselsohr.Store.SQLite.Open (OpenError (..), Wait (..), requestWait)
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))

exportTests :: TestTree
exportTests =
    testGroup
        "Export"
        [ testCase "it returns every article, the newest first, and leaves all files as they were" . withStored $ \directory root stored -> do
            fill stored
            -- Some articles were added at the same time, and more than one page of them is read.
            SQL.execute_ stored "UPDATE article SET created_at = created_at / 3 WHERE title LIKE 'Filler%'"
            SQL.execute_ stored "UPDATE article SET state = 'read' WHERE rowid % 2 = 0"
            before <- contents directory

            exported <- allArticles 0 root collection >>= requireRight
            contents directory >>= assertSame before
            articles <- SQL.query_ stored selectArticles >>= mapM (fmap storedArticle . requireRight . fromArticleRow)
            assertSame (sortOn (\article -> (Down (articleCreatedAt article), articleId article)) articles) exported
            [length (filter ((== state) . articleState) exported) | state <- [Unread, Read]] @?= [31, 31]
        , testCase "nothing locks the collection while the articles are used" . withStored $ \_ root stored -> do
            exported <- allArticles 0 root collection
            SQL.withExclusiveTransaction stored (pure ())
            length <$> exported @?= Right 2
        , testCase "it waits longer than a request" . withStored $ \_ root stored -> do
            SQL.execute_ stored "BEGIN EXCLUSIVE"
            let release = threadDelay (ceiling (1.4 * waitSeconds requestWait * 1000000)) >> SQL.execute_ stored "ROLLBACK"
            exported <- blockedUntil release (allArticles 5 root collection)
            length <$> exported @?= Right 2
        , testCase "a collection that can’t be backed up can’t be exported either" . withStored $ \_ root stored -> do
            allArticles 0 root otherCollection >>= refusal (CopyFailed (NotOpened Missing))
            SQL.execute_ stored "BEGIN EXCLUSIVE"
            allArticles 0 root collection >>= refusal (CopyFailed (NotOpened Busy))
            SQL.execute_ stored "ROLLBACK"
            mapM_ (SQL.execute_ stored) ["DELETE FROM capability_permission", "DELETE FROM capability"]
            allArticles 0 root collection >>= refusal (CopyFailed (Refused NoOwner))
        , testCase "one malformed article among valid ones fails the export" $
            forM_ malformations $ \change ->
                withStored $ \_ root stored -> do
                    fill stored
                    allArticles 0 root collection >>= (@?= Right 62) . fmap length
                    SQL.execute_ stored change
                    allArticles 0 root collection >>= refusal MalformedArticle
        ]
  where
    -- The check of the copy accepts these, because it doesn’t decode the articles.
    malformations =
        [ "UPDATE article SET title = ' ' WHERE title LIKE 'Filler 30 %'"
        , "UPDATE article SET title = CAST(x'FF' AS TEXT) WHERE title LIKE 'Filler 30 %'"
        , "UPDATE article SET url = 'ftp://example.com/' WHERE title LIKE 'Filler 30 %'"
        , "UPDATE article_tag SET tag = 'Upper case' WHERE tag = 'haskell'"
        ]

refusal :: ExportError -> Either ExportError [Article] -> Assertion
refusal expected result = (length <$> result) @?= Left expected
