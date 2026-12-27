{- |
Module      : ExportTests
Description : Tests of reading all articles of a collection for an export

How the command writes the articles, and what a server can do meanwhile, is tested in @test-app@.
-}
module ExportTests (exportTests) where

import CollectionFiles
import Control.Monad (forM_)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Database (withConnection, withExclusiveTransaction)
import Eselsohr.Article (Article (..), ArticleState (..))
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store.SQLite.Backup (BackupError (..))
import Eselsohr.Store.SQLite.Check (CopyError (..))
import Eselsohr.Store.SQLite.Codec (StoredArticle (..), fromArticleRow)
import Eselsohr.Store.SQLite.Export
import Eselsohr.Store.SQLite.Open (OpenError (..))
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))

exportTests :: TestTree
exportTests =
    testGroup
        "Export"
        [ testCase "it returns every article, the newest first, and leaves all files as they were" . withStored $ \root stored -> do
            addFillers stored
            -- Some articles were added at the same time, and more than one page of them is read.
            SQL.execute_ stored "UPDATE article SET created_at = created_at / 3 WHERE title LIKE 'Filler%'"
            SQL.execute_ stored "UPDATE article SET state = 'read' WHERE rowid % 2 = 0"

            exported <- keepingFiles root (allArticles (waitFor 0) root collection) >>= requireRight
            articles <- SQL.query_ stored selectArticles >>= mapM (fmap storedArticle . requireRight . fromArticleRow)
            assertSame (sortOn (\article -> (Down (articleCreatedAt article), articleId article)) articles) exported
            [length (filter ((== state) . articleState) exported) | state <- [Unread, Read]] @?= [31, 31]
        , testCase "nothing locks the collection while the articles are used" . withStored $ \root stored -> do
            exported <- allArticles (waitFor 0) root collection
            withExclusiveTransaction stored (pure ())
            length <$> exported @?= Right 2
        , testCase "it waits longer than a request" . withStored $ \root stored -> do
            exported <- withLongLock stored "BEGIN EXCLUSIVE" (allArticles (waitFor 5) root collection)
            length <$> exported @?= Right 2
        , testCase "a collection that can’t be backed up can’t be exported either" . withStored $ \root stored -> do
            allArticles (waitFor 0) root otherCollection >>= refusal (CopyFailed (NotOpened Missing))
            SQL.execute_ stored "BEGIN EXCLUSIVE"
            allArticles (waitFor 0) root collection >>= refusal (CopyFailed (NotOpened Busy))
            SQL.execute_ stored "ROLLBACK"
            mapM_ (SQL.execute_ stored) ["DELETE FROM capability_permission", "DELETE FROM capability"]
            allArticles (waitFor 0) root collection >>= refusal (CopyFailed (Refused NoOwner))
        , testCase "a collection with another text encoding is refused" . withDirectory $ \_ root -> do
            withConnection (pathIn root) $ \connection -> do
                SQL.execute_ connection "PRAGMA encoding = 'UTF-16le'"
                createSchema connection collection
            allArticles (waitFor 0) root collection >>= refusal (CopyFailed (Refused ForeignSchema))
        , testCase "one malformed article among valid ones fails the export" $
            forM_ malformations $ \malformation ->
                withStored $ \root stored -> do
                    addFillers stored
                    allArticles (waitFor 0) root collection >>= (@?= Right 62) . fmap length
                    SQL.execute_ stored malformation
                    allArticles (waitFor 0) root collection >>= refusal MalformedArticle
        ]
  where
    -- The check of the copy accepts these.
    malformations =
        [ "UPDATE article SET title = ' ' WHERE title LIKE 'Filler 30 %'"
        , "UPDATE article SET title = CAST(x'FF' AS TEXT) WHERE title LIKE 'Filler 30 %'"
        , "UPDATE article SET url = 'ftp://example.com/' WHERE title LIKE 'Filler 30 %'"
        , "UPDATE article_tag SET tag = 'Upper case' WHERE tag = 'haskell'"
        ]

refusal :: ExportError -> Either ExportError [Article] -> Assertion
refusal expected result = (length <$> result) @?= Left expected
