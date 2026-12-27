{- |
Module      : ArticleDeletionTests
Description : Tests of deleting an article
-}
module ArticleDeletionTests (articleDeletionTests) where

import Control.Monad (forM_, (>=>))
import Data.Foldable (toList)
import Data.Int (Int64)
import Database.SQLite.Simple (Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Capability
import Eselsohr.Store.SQLite.Articles
import Eselsohr.Store.SQLite.Codec
import LinkTree
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

articleDeletionTests :: TestTree
articleDeletionTests =
    testGroup
        "Deletion of an article"
        [ testCase "an article is deleted whatever its revision and contents are" $
            forM_ ["revision = 0", "revision = 9223372036854775807, state = 'read'", "title = ' malformed '"] $ \assignment -> withBoth $ \connection owner -> do
                SQL.execute connection ("UPDATE article SET " <> assignment <> " WHERE id = ?") (Only (valid (toArticleBytes articleIdentifier)))
                deleteArticle owner articleIdentifier >>= (@?= Right ())
                storedArticles connection >>= assertSame [otherArticle]
        , testCase "DeleteArticles alone permits a deletion, and no other permission does" $
            forM_ [([DeleteArticles], Right (), [otherArticle]), (without DeleteArticles, Left StoreDenied, bothArticles)] $ \(permissions, expected, remaining) -> withBoth $ \connection _ -> do
                holder <- linkWith connection permissions WholeCollection
                deleteArticle holder articleIdentifier >>= (@?= expected)
                storedArticles connection >>= assertSame remaining
        , testCase "a link to one article deletes only this one, and then no longer exists" . withBoth $ \connection _ -> do
            holder <- linkWith connection [DeleteArticles] (OneArticle articleIdentifier)
            forM_ [otherIdentifier, newIdentifier] $ deleteArticle holder >=> (@?= Left StoreDenied)
            storedArticles connection >>= assertSame bothArticles

            deleteArticle holder articleIdentifier >>= (@?= Right ())
            storedArticles connection >>= assertSame [otherArticle]
            deleteArticle holder articleIdentifier >>= (@?= Left StoreDenied)
        , testCase "the links to an article go with it, and all others stay"
            . forM_ [(articleIdentifier, [3, 4]), (otherIdentifier, [7])]
            $ \(identifier, numbers) -> withTree $ \connection -> do
                deleteArticle (holderOf connection 1) identifier >>= (@?= Right ())
                storedGrants connection >>= assertSame [stored | stored <- toList grantTree, not (any (`isNumber` stored) numbers)]
                SQL.query_ connection "SELECT count(*) FROM capability_permission WHERE capability_id NOT IN (SELECT id FROM capability)" >>= (@?= [Only (0 :: Int64)])
        , testCase "a missing article has the same result, and nothing changes" . withTree $ \connection -> do
            before <- SQL.query_ connection "SELECT total_changes()" :: IO [Only Int64]
            deleteArticle (holderOf connection 1) newIdentifier >>= (@?= Right ())
            SQL.query_ connection "SELECT total_changes()" >>= (@?= before)
        , testCase "a denial comes before any access to articles" . withBoth $ \connection _ -> do
            holder <- linkWith connection [ReadArticles] WholeCollection
            withoutForeignKeys connection (SQL.execute_ connection "DROP TABLE article")
            deleteArticle holder articleIdentifier >>= (@?= Left StoreDenied)
        ]
