{- |
Module      : GrantTests
Description : Protected grant description tests
-}
module GrantTests (grantTests) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as ByteString
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Set qualified as Set
import Database.SQLite.Simple (Connection (..), Only (..))
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3.Direct qualified as Direct
import Eselsohr.Capability
import Eselsohr.Store (DescribedGrant (..), DescribedUnopened (..), GrantDescription (..), GrantSummary (..))
import Eselsohr.Store.SQLite.Articles (StoreError (..))
import Eselsohr.Store.SQLite.Bearer (newBearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Delete (deleteCollection)
import Eselsohr.Store.SQLite.Grants (describeGrant)
import LinkTree hiding (instant)
import OwnedCollection
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

grantTests :: TestTree
grantTests =
    testGroup
        "Grant description"
        [ testCase "the owner sees every permission on the whole collection without expiration" . withGrantDatabase $ \connection -> do
            owner <- bearerFor goldenToken
            describeGrant connection owner (pure instant)
                >>= (@?= Right (UsableGrant (DescribedGrant instant (GrantSummary (Set.fromList [minBound .. maxBound]) (WholeCollection collection) Nothing (Set.fromList [minBound .. maxBound]) Nothing))))
        , testCase "a delegated reader sees its permissions, article, and deadline, but not its petname" . withGrantDatabase $ \connection -> do
            insertGrant connection collection reader
            child <- bearerFor zeroToken
            describeGrant connection child (pure instant)
                >>= (@?= Right (UsableGrant (DescribedGrant instant (GrantSummary (Set.singleton ReadArticles) (OneArticle collection articleIdentifier) (Just deadline) Set.empty Nothing))))
        , testCase "an add-only contributor sees only its own grant" . withGrantDatabase $ \connection -> do
            insertGrant connection collection contributor
            child <- bearerFor zeroToken
            describeGrant connection child (pure instant)
                >>= (@?= Right (UsableGrant (DescribedGrant instant (GrantSummary (Set.singleton AddArticles) (WholeCollection collection) (Just deadline) Set.empty Nothing))))
        , testCase "a contributor with limited additions sees how many are left, also none, but nothing if the number is invalid" . withGrantDatabase $ \connection -> do
            insertGrant connection collection contributor
            child <- bearerFor zeroToken
            let describedWith additions = do
                    SQL.execute connection "UPDATE capability SET additions_left = ? WHERE token_hash = ?" (additions :: Int, zeroDigest)
                    describeGrant connection child (pure instant)
            forM_ [(1000, 1000), (1, 1), (0, 0)] $ \(stored, additions) ->
                describedWith stored
                    >>= (@?= Right (UsableGrant (DescribedGrant instant (GrantSummary (Set.singleton AddArticles) (WholeCollection collection) (Just deadline) Set.empty (Just additions)))))
            describedWith 1001 >>= (@?= Left StoreCorrupt)
        , testCase "unknown, expired, and revoked bearers are denied" . withGrantDatabase $ \connection -> do
            insertGrant connection collection reader
            child <- bearerFor zeroToken
            unknown <- requireRight (newBearer collection (ByteString.replicate 32 0xee))

            describeGrant connection unknown (pure instant) >>= (@?= Left StoreDenied)
            describeGrant connection child (pure deadline) >>= (@?= Left StoreDenied)
            SQL.execute connection "DELETE FROM capability WHERE token_hash = ?" (Only zeroDigest)
            describeGrant connection child (pure instant) >>= (@?= Left StoreDenied)
        , testCase "a one-time grant that nobody has opened is described only by its deadline, until it expires" . withGrantDatabase $ \connection -> do
            insertGrant connection collection (inState (Just Unopened) contributor)
            child <- bearerFor zeroToken
            describeGrant connection child (pure instant) >>= (@?= Right (UnopenedGrant (DescribedUnopened instant deadline)))
            describeGrant connection child (pure deadline) >>= (@?= Left StoreDenied)
            SQL.execute_ connection "UPDATE capability SET one_time = 'opened' WHERE one_time = 'unopened'"
            describeGrant connection child (pure instant)
                >>= (@?= Right (UsableGrant (DescribedGrant instant (GrantSummary (Set.singleton AddArticles) (WholeCollection collection) (Just deadline) Set.empty Nothing))))
        , testCase "everything else is denied to an unopened grant with every permission, and changes nothing" $
            forM_ (("deletion of the collection", \connection -> deleteCollection connection (bearerOf 5)) : drop 1 (readsOf 5) <> everyWriteOf 5) $ \(name, operation) ->
                forM_ [Nothing, Just Opened, Just Unopened] $ \state -> withGrants (treeWith state 5) $ \_ connection -> do
                    before <- contents connection
                    result <- operation connection (pure instant)
                    (name, state, result) @?= (name, state, if state == Just Unopened || name == "deletion of the collection" then Left StoreDenied else Right ())
                    unless (result == Right ()) (contents connection >>= (@?= before))
        , testCase "the clock is sampled once inside the read transaction" . withGrantDatabase $ \connection -> do
            owner <- bearerFor goldenToken
            samples <- newIORef []
            let clock = do
                    autocommit <- Direct.getAutoCommit (connectionHandle connection)
                    modifyIORef' samples (autocommit :)
                    pure instant
            _ <- describeGrant connection owner clock
            readIORef samples >>= (@?= [False])
            Direct.getAutoCommit (connectionHandle connection) >>= (@?= True)
        ]
  where
    reader = childFixture{storedGrant = (storedGrant childFixture){grantExpiresAt = Just deadline}, storedTokenHash = zeroDigest}
    contributor =
        StoredGrant
            { storedGrant = GrantSnapshot childIdentifier (Just rootIdentifier) (WholeCollection collection) (Set.singleton AddArticles) (Just deadline) 1 Nothing Nothing
            , storedTokenHash = zeroDigest
            , storedPetname = Just "contributor"
            }
    contents connection = mapM (SQL.query_ connection) ["SELECT * FROM article", "SELECT * FROM article_tag", "SELECT * FROM capability", "SELECT * FROM capability_permission"] :: IO [[[SQL.SQLData]]]

withGrantDatabase :: (Connection -> IO a) -> IO a
withGrantDatabase use = withOwner [articleFixture] $ \_ connection _ -> use connection
