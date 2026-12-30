{- |
Module      : ReadTests
Description : Tests of reading an article, and of reading malformed ones
-}
module ReadTests (readTests) where

import CollectionFiles (addFillers)
import Control.Monad (forM_, void, (>=>))
import Data.Foldable (for_)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Eselsohr.Article (Article (..))
import Eselsohr.Capability
import Eselsohr.Listing (Filter (..), unlimited)
import Eselsohr.SQLite (Only (..))
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store.SQLite.Articles
import Eselsohr.Store.SQLite.Codec (StoredArticle (..))
import Eselsohr.Store.SQLite.Holder (Holder (..))
import LinkTree
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

readTests :: TestTree
readTests =
    testGroup
        "Reads"
        [ testCase "an article is returned with its revision, and a missing one as nothing" . withBoth $ \_ owner -> do
            readArticle owner articleIdentifier >>= assertSame (Right (Just articleFixture))
            readArticle owner otherIdentifier >>= assertSame (Right (Just otherArticle))
            readArticle owner newIdentifier >>= assertSame (Right Nothing)
        , testCase "a link to one article reads only this one" . withBoth $ \connection _ -> do
            holder <- linkWith connection [ReadArticles] (OneArticle articleIdentifier)
            readArticle holder articleIdentifier >>= assertSame (Right (Just articleFixture))
            for_ [otherIdentifier, newIdentifier] $ readArticle holder >=> assertLeft StoreDenied
        , testCase "every article is returned at once, the newest first" . withBoth $ \connection owner -> do
            -- Some articles were added at the same time, and they fill more than one page of a list.
            addFillers connection
            SQL.execute_ connection "UPDATE article SET created_at = created_at / 3 WHERE title LIKE 'Filler%'"
            stored <- storedArticles connection
            length stored @?= 62
            readAllArticles owner >>= assertSame (Right (sortOn (\(StoredArticle article _) -> (Down (articleCreatedAt article), articleId article)) stored))
        , testCase "a link reads every article only with ReadArticles on the whole collection" . withBoth $ \connection _ -> do
            linkWith connection [ReadArticles] WholeCollection >>= readAllArticles >>= requireRight >>= (@?= 2) . length
            linkWith connection (without ReadArticles) WholeCollection >>= readAllArticles >>= assertLeft StoreDenied
            linkWith connection [minBound .. maxBound] (OneArticle articleIdentifier) >>= readAllArticles >>= assertLeft StoreDenied
        , testCase "a denial comes before any access to articles" . withBoth $ \connection owner -> do
            holder <- linkWith connection (without ReadArticles) WholeCollection
            withoutForeignKeys connection (SQL.execute_ connection "DROP TABLE article")
            readArticle holder articleIdentifier >>= assertLeft StoreDenied
            readArticle owner articleIdentifier >>= assertLeft StoreFault
        , testCase "a malformed article is corruption, but not for a read of another one" $
            forM_ ["''", "CAST(x'ff' AS TEXT)"] $ \title -> withBoth $ \connection owner -> do
                SQL.execute_ connection "PRAGMA ignore_check_constraints = ON"
                SQL.execute_ connection ("UPDATE article SET title = " <> title <> " WHERE revision = 7")
                readArticle owner articleIdentifier >>= assertSame (Right (Just articleFixture))
                readArticle owner otherIdentifier >>= assertLeft StoreCorrupt
        , testCase "two articles with the same identifier are corruption" . withBoth $ \connection owner -> do
            replaceArticles connection "SELECT * FROM article UNION ALL SELECT * FROM article"
            for_ (bothReads owner) (>>= assertLeft StoreCorrupt)
        , testCase "every malformed value is corruption"
            . forM_
                [ "UPDATE article SET title = ''"
                , "UPDATE article SET url = 'invalid'"
                , "UPDATE article SET state = 'unknown'"
                , "UPDATE article SET title = CAST(x'ff' AS TEXT)"
                , "UPDATE article SET created_at = 'private stored value'"
                , "UPDATE article SET revision = -1"
                , "UPDATE article SET revision = 1.5"
                , "UPDATE article SET id = x'00'"
                , "UPDATE article_tag SET tag = upper(tag)"
                , "UPDATE article_tag SET tag = tag || ' '"
                , "INSERT INTO article_tag SELECT id, CAST(x'ff' AS TEXT) FROM article"
                , "INSERT INTO article_tag SELECT id, 'tag ' || column1 FROM article, (VALUES (1), (2), (3), (4), (5), (6), (7), (8), (9))"
                ]
            $ \damage -> withBoth $ \connection owner -> do
                replaceArticles connection "SELECT * FROM article"
                withoutForeignKeys connection (SQL.execute_ connection damage)
                results <- sequence [void <$> listArticles owner (unlimited Everything 1) Nothing, void <$> readAllArticles owner]
                (damage, results) @?= (damage, [Left StoreCorrupt, Left StoreCorrupt])
        , testCase "a malformed article fails the read after its transaction has been committed" . withBoth $ \connection owner -> do
            SQL.execute_ connection "UPDATE article SET url = 'invalid ' || revision"
            -- Only a commit keeps this write, because a failure inside the transaction rolls it back.
            let writing = owner{holderClock = instant <$ SQL.execute_ connection "UPDATE article SET revision = 42"}
            for_ ((void <$> readAllArticles writing) : bothReads writing) $ \readMalformed -> do
                SQL.execute_ connection "UPDATE article SET revision = 0"
                readMalformed >>= (@?= Left StoreCorrupt)
                SQL.query_ connection "SELECT DISTINCT revision FROM article" >>= (@?= [Only (42 :: Int)])
        ]
  where
    bothReads holder = [void <$> readArticle holder articleIdentifier, void <$> listArticles holder (unlimited Everything 1) Nothing]
