{- |
Module      : AuthorityTests
Description : Tests of the stored links that an operation loads before it runs

Every operation loads the presented link and all links above it.
Most tests present link 5, the last one of a chain that is as deep as possible, and read a list with it.
-}
module AuthorityTests (authorityTests) where

import Control.Monad (forM_, void)
import Data.ByteString qualified as ByteString
import Data.Set qualified as Set
import Data.Time (addUTCTime)
import Database.SQLite.Simple (Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Capability
import Eselsohr.Listing (Filter (..), unlimited)
import Eselsohr.Store.SQLite.Articles
import Eselsohr.Store.SQLite.Bearer (bearerHash)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Holder (Holder (..))
import LinkTree
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

authorityTests :: TestTree
authorityTests =
    testGroup
        "Authority of a link"
        [ testCase "a link at depth four is valid until the moment of its deadline" . withChain $ \connection ->
            forM_ [(later 90 `minus` 0.000001, Right ()), (later 90, Left StoreDenied), (addUTCTime 0.000001 (later 90), Left StoreDenied)] $ \(now, expected) ->
                use (holderOf connection 5){holderClock = pure now} >>= (@?= expected)
        , testCase "a link is denied if one above it is missing or permits less than the one below it"
            . forM_
                [ "DELETE FROM capability WHERE depth = 0"
                , "DELETE FROM capability WHERE depth = 1"
                , "DELETE FROM capability WHERE depth = 2"
                , "DELETE FROM capability WHERE depth = 3"
                , "UPDATE capability SET parent_id = (SELECT id FROM capability WHERE depth = 4) WHERE depth = 2"
                , "UPDATE capability SET depth = 1 WHERE depth = 2"
                , "DELETE FROM capability_permission WHERE permission = 'delegate' AND capability_id IN (SELECT id FROM capability WHERE depth >= 2)"
                , "DELETE FROM capability_permission WHERE permission = 'read' AND capability_id = (SELECT id FROM capability WHERE depth = 2)"
                , "UPDATE capability SET expires_at = 1800000030000000 WHERE depth = 2" -- The link below it is valid for longer.
                , "UPDATE capability SET scope_article_id = (SELECT id FROM article LIMIT 1) WHERE depth = 2"
                ]
            $ \damage -> withChain $ \connection -> do
                withoutForeignKeys connection (SQL.execute_ connection damage)
                result <- await (use (holderOf connection 5))
                (damage, result) @?= (damage, Left StoreDenied)
                assertAutocommit connection
        , testCase "a sixth link is not loaded" . withChain $ \connection -> do
            insertGrant connection (link 1 6)
            SQL.execute connection "UPDATE capability SET parent_id = ? WHERE id = ?" (valid (toCapabilityBytes (identifierOf 6)), valid (toCapabilityBytes (identifierOf 2)))
            -- Loading the link of the owner, which is the sixth one now, would be corruption.
            SQL.execute_ connection "UPDATE capability SET petname = CAST(x'ff' AS TEXT) WHERE parent_id IS NULL"
            use (holderOf connection 5) >>= (@?= Left StoreDenied)
        , testCase "a malformed link above the presented one is corruption"
            . forM_
                [ "UPDATE capability_permission SET permission = 'unknown' WHERE permission = 'read' AND capability_id = (SELECT id FROM capability WHERE depth = 2)"
                , "UPDATE capability SET petname = CAST(x'ff' AS TEXT) WHERE depth = 2"
                , "UPDATE capability SET depth = 99 WHERE depth = 2"
                ]
            $ \damage -> withChain $ \connection -> do
                SQL.execute_ connection "PRAGMA ignore_check_constraints = ON"
                SQL.execute_ connection damage
                result <- use (holderOf connection 5)
                (damage, result) @?= (damage, Left StoreCorrupt)
        , testCase "an unknown permission beside all known ones is corruption" $
            forM_ [2, 4 :: Int] $ \depth -> withChain $ \connection -> do
                SQL.execute_ connection "PRAGMA ignore_check_constraints = ON"
                SQL.execute connection "DELETE FROM capability_permission WHERE capability_id = (SELECT id FROM capability WHERE depth = ?)" (Only depth)
                -- The unknown one sorts last, so a query for only as many rows as there are permissions would miss it.
                SQL.execute connection "INSERT INTO capability_permission SELECT (SELECT id FROM capability WHERE depth = ?), permission FROM (SELECT permission FROM capability_permission JOIN capability ON capability_id = id WHERE depth = 0 UNION SELECT 'zzz')" (Only depth)
                [Only count] <- SQL.query connection "SELECT count(*) FROM capability_permission JOIN capability ON capability_id = id WHERE depth = ?" (Only depth)
                count @?= (10 :: Int)
                use (holderOf connection 5) >>= (@?= Left StoreCorrupt)
        , testCase "two links with the same identifier are corruption at every level" $
            forM_ [0 .. 4 :: Int] $ \depth -> withChain $ \connection -> do
                withoutForeignKeys connection $ do
                    SQL.execute connection "CREATE TABLE copy AS SELECT * FROM capability UNION ALL SELECT * FROM capability WHERE depth = ?" (Only depth)
                    mapM_ (SQL.execute_ connection) ["DROP TABLE capability", "ALTER TABLE copy RENAME TO capability"]
                result <- use (holderOf connection 5)
                (depth, result) @?= (depth, Left StoreCorrupt)
        , testCase "two links without a parent are corruption" . withChain $ \connection -> do
            SQL.execute_ connection "DROP INDEX one_root"
            insertGrant connection ownerLink{storedGrant = (storedGrant ownerLink){grantId = identifierOf 9}, storedTokenHash = ByteString.replicate 32 0}
            use (holderOf connection 1) >>= (@?= Left StoreCorrupt)
        , testCase "the version and the collection of the file are checked again" . withChain $ \connection -> do
            SQL.execute_ connection "PRAGMA user_version = 2"
            use (holderOf connection 1) >>= (@?= Left StoreFault)
            SQL.execute connection "UPDATE collection_meta SET collection_id = ?" (Only (valid (toCollectionBytes otherCollection)))
            use (holderOf connection 1) >>= (@?= Left StoreCorrupt)
        , testGroup
            "each read and each write checks the version of the file and all links above its own"
            [ testCase name . withTree $ \connection -> do
                SQL.execute_ connection "PRAGMA user_version = 2"
                operation (holderOf connection 5) >>= (@?= Left StoreFault)
                SQL.execute_ connection "PRAGMA user_version = 1"
                SQL.execute connection "UPDATE capability SET expires_at = ? WHERE token_hash = ?" (valid (toTimestamp instant), bearerHash (bearerOf 2))
                operation (holderOf connection 5) >>= (@?= Left StoreDenied)
            | (name, operation) <- everyRead <> everyWrite
            ]
        ]
  where
    withChain = withGrants (ownerLink : [atDepth depth (link depth (depth + 1)) | depth <- [1 .. 4]])
    link parent number = grantBelow parent number (Set.fromList [ReadArticles, Delegate]) WholeCollection 90 Nothing
    use :: Holder -> IO (Either StoreError ())
    use holder = void <$> listArticles holder (unlimited Everything 1) Nothing
    minus time seconds = addUTCTime (negate seconds) time
