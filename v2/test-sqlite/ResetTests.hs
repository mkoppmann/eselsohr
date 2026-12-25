{- |
Module      : ResetTests
Description : Tests of replacing the owner grant of a collection

The tests reset the collection of 'grantTree' and compare its grants, articles, and bearers from before with those afterward.
A generator that waits, throws, or removes the journal stops a reset in the middle of its transaction.
-}
module ResetTests (resetTests) where

import BackupTests (contents, withStored, withStoredFile)
import Control.Concurrent (threadDelay)
import Control.Exception (throwIO, try)
import Control.Monad (forM_, void, when)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection, SQLData)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article (ArticleState (..))
import Eselsohr.Capability (GrantSnapshot (..), Permission (..), Scope (..))
import Eselsohr.Store (DescribedGrant (..), GrantView (..))
import Eselsohr.Store.SQLite.Articles (StoreError (..), changeReadState, readArticle)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, bearerHash, renderBearer)
import Eselsohr.Store.SQLite.Codec (StoredGrant (..), toCollectionBytes)
import Eselsohr.Store.SQLite.Delete (deleteCollection)
import Eselsohr.Store.SQLite.Descendants (listLinks)
import Eselsohr.Store.SQLite.Grants (describeGrant)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, OpenError (..), Wait (..), collectionPath, requestWait, withExistingFile)
import Eselsohr.Store.SQLite.Reset
import LinkTree
import SqliteFixtures
import System.Directory (copyFile, removeFile)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

resetTests :: TestTree
resetTests = testGroup "Reset of the owner" [resultTests, orderTests, failureTests]

------------------------------------------------------------------------
-- Results
------------------------------------------------------------------------

resultTests :: TestTree
resultTests =
    testGroup
        "Results"
        [ testCase "a new owner grant takes the place of all others, and the articles stay" . withStored $ \_ root stored -> do
            articles <- articleRows stored
            forM_ [1, 5] $ \number -> describeGrant stored (bearerOf number) (pure instant) >>= requireRight
            bearer <- resetOwner fixedBytes 0 root collection >>= requireReset

            assertReplaced stored bearer
            articleRows stored >>= assertSame articles
            forM_ [1, 5] $ \number -> forM_ (operationsOf (bearerOf number) <> writesOf number) $ \(name, operation) -> do
                result <- operation stored (pure instant)
                (number, name, result) @?= (number, name, Left StoreDenied)
            described <- describeGrant stored bearer (pure instant) >>= requireRight
            let view = describedGrant described
            (viewPermissions view, viewScope view, viewExpiresAt view) @?= (everyPermission, WholeCollection collection, Nothing)
            deleteCollection stored bearer (pure instant) >>= (@?= Right ())
        , testCase "another reset ends the link of the one before" . withStored $ \_ root stored -> do
            let generator byte count = pure (ByteString.replicate count byte)
            first' <- resetOwner (generator 1) 0 root collection >>= requireReset
            second <- resetOwner (generator 2) 0 root collection >>= requireReset
            assertReplaced stored second
            describeGrant stored first' (pure instant) >>= (@?= Left StoreDenied) . void
        , testCase "the file contains the hash of the new bearer, but neither its secret nor the previous hashes and names" . withStored $ \_ root _ -> do
            let path = collectionPath root collection
                previous = map storedTokenHash (toList grantTree) <> map encodeUtf8 ["Tablet", "Contributor"]
                contained values = (\file -> filter (`ByteString.isInfixOf` file) values) <$> ByteString.readFile path
            contained previous >>= (@?= previous)
            bearer <- resetOwner fixedBytes 0 root collection >>= requireReset
            secret <- fixedBytes 32
            contained (bearerHash bearer : secret : encodeUtf8 (renderBearer bearer) : previous) >>= (@?= [bearerHash bearer])
        , testCase "it changes no file of another collection" . withStoredFile $ \directory root -> do
            let path = collectionPath root collection
                neighbor = collectionPath root otherCollection
            copyFile path neighbor
            identity <- requireRight (toCollectionBytes otherCollection)
            SQL.withConnection neighbor $ \connection -> SQL.execute connection "UPDATE collection_meta SET collection_id = ?" (SQL.Only identity)
            before <- contents directory
            _ <- resetOwner fixedBytes 0 root collection >>= requireReset
            after <- contents directory
            assertBool "nothing changed" (after /= before)
            assertSame (filter ((/= path) . fst) before) (filter ((/= path) . fst) after)
        , testCase "malformed grants and those that refer to nothing are replaced too"
            $ forM_
                [ ["DELETE FROM capability_permission"]
                , ["UPDATE capability SET petname = '', id = zeroblob(16) WHERE parent_id IS NULL"]
                , ["UPDATE capability SET token_hash = zeroblob(32) WHERE parent_id IS NULL"]
                , ["UPDATE capability SET parent_id = (SELECT id FROM capability WHERE depth = 3) WHERE depth = 2 AND petname = 'Tablet'"]
                , ["UPDATE capability SET parent_id = zeroblob(16) WHERE depth = 3", "INSERT INTO capability_permission (capability_id, permission) VALUES (zeroblob(16), 'read')"]
                ]
            $ \damage -> withStored $ \_ root stored -> do
                SQL.execute_ stored "PRAGMA foreign_keys = OFF"
                mapM_ (SQL.execute_ stored) damage
                resetOwner fixedBytes 0 root collection >>= requireReset >>= assertReplaced stored
        ]

------------------------------------------------------------------------
-- Other connections
------------------------------------------------------------------------

orderTests :: TestTree
orderTests =
    testGroup
        "Order with other operations"
        [ testCase "writes that wait for a reset are denied" $
            forM_ (writesOf 5) $ \(name, write) -> withStored $ \_ root stored -> do
                (reset, written) <- interleaved (\hold -> resetOwner (holding hold) 0 root collection) (write stored (pure instant))
                (name, written) @?= (name, Left StoreDenied)
                requireReset reset >>= assertReplaced stored
        , testCase "writes that began before a reset finish, and it replaces the links that they stored" $
            forM_ (writesOf 5) $ \(name, write) -> withStored $ \_ root stored -> do
                (written, reset) <- interleaved (write stored) (resetOwner fixedBytes 1 root collection)
                (name, written) @?= (name, Right ())
                requireReset reset >>= assertReplaced stored
        , testCase "reads see the previous grants until the reset commits" . withStored $ \_ root stored -> do
            let readBeside count = do
                    when (count == 32) $ storedGrants stored >>= assertSame (toList grantTree)
                    fixedBytes count
            resetOwner readBeside 0 root collection >>= requireReset >>= assertReplaced stored
        , testCase "it waits longer than a request, whatever the lock is" $
            forM_ ["BEGIN EXCLUSIVE", "BEGIN IMMEDIATE"] $ \begin -> withStored $ \_ root stored -> do
                SQL.execute_ stored begin
                let release = threadDelay (ceiling (1.4 * waitSeconds requestWait * 1000000)) >> SQL.execute_ stored "ROLLBACK"
                blockedUntil release (resetOwner fixedBytes 5 root collection) >>= requireReset >>= assertReplaced stored
        ]
  where
    -- The second use of the generator comes after the previous grants were deleted.
    holding hold count = when (count == 32) (void hold) >> fixedBytes count

------------------------------------------------------------------------
-- Failures
------------------------------------------------------------------------

failureTests :: TestTree
failureTests =
    testGroup
        "Failures"
        [ testCase "an interrupted reset keeps every grant" . withStoredFile $ \directory root -> do
            before <- contents directory
            uses <- newIORef (0 :: Int)
            let interrupted count = do
                    use <- atomicModifyIORef' uses (\earlier -> (earlier + 1, earlier + 1))
                    when (use == 2) $ do
                        during <- contents directory
                        assertBool "nothing was written yet" (map fst during /= map fst before)
                        throwIO CallbackFailure
                    fixedBytes count
            outcome <- try (resetOwner interrupted 0 root collection)
            either (@?= CallbackFailure) (const (assertFailure "the reset was not interrupted")) outcome
            contents directory >>= assertSame before
        , testCase "a generator with too few bytes keeps every grant" . withStoredFile $ \directory root -> do
            before <- contents directory
            forM_ [16, 32] $ \short -> do
                resetOwner (\count -> fixedBytes (if count == short then count - 1 else count)) 0 root collection >>= assertRefused NotStored
                contents directory >>= assertSame before
        , testCase "an error at the end of the commit leaves only the new grant, and another reset succeeds" . withStored $ \_ root stored -> do
            -- SQLite can’t remove the journal then, which is the last step of a commit.
            let withoutJournal count = do
                    when (count == 32) $ removeFile (collectionPath root collection <> "-journal")
                    fixedBytes count
            resetOwner withoutJournal 0 root collection >>= assertRefused Unconfirmed
            remaining <- storedGrants stored
            map (grantParentId . storedGrant) remaining @?= [Nothing]
            describeGrant stored (bearerOf 1) (pure instant) >>= (@?= Left StoreDenied) . void

            resetOwner (pure . (`ByteString.replicate` 3)) 0 root collection >>= requireReset >>= assertReplaced stored
        , testCase "a commit that a lasting read blocks keeps every grant" . withStored $ \_ root stored -> do
            SQL.execute_ stored "BEGIN DEFERRED"
            storedGrants stored >>= assertSame (toList grantTree)
            -- The commit doesn’t wait as long as the start would.
            await (resetOwner fixedBytes 5 root collection) >>= assertRefused (Unopened Busy)
            SQL.execute_ stored "ROLLBACK"
            storedGrants stored >>= assertSame (toList grantTree)
        , testCase "a collection that stays blocked is unchanged" . withStored $ \directory root stored -> do
            before <- contents directory
            forM_ ["BEGIN EXCLUSIVE", "BEGIN IMMEDIATE"] $ \begin -> do
                SQL.execute_ stored begin
                resetOwner fixedBytes 0.1 root collection >>= assertRefused (Unopened Busy)
                SQL.execute_ stored "ROLLBACK"
            contents directory >>= assertSame before
        , refused "a missing collection" (Unopened Missing) (removeFile . (`collectionPath` collection))
        , refused "a collection with another identity" (Unopened InvalidMetadata) $ \root -> do
            identity <- requireRight (toCollectionBytes otherCollection)
            changing root $ \connection -> SQL.execute connection "UPDATE collection_meta SET collection_id = ?" (SQL.Only identity)
        , refused "a newer schema version" (Unopened UnsupportedSchema) (`changing` (`SQL.execute_` "PRAGMA user_version = 2"))
        , refused "a write-ahead log" NotStored $ \root ->
            changing root $ \connection -> void (SQL.query_ connection "PRAGMA journal_mode = WAL" :: IO [[SQLData]])
        , refused "a deleted collection" NoOwnerGrant $ \root ->
            changing root $ \connection -> deleteCollection connection (bearerOf 1) (pure instant) >>= (@?= Right ())
        , refused "a collection that lost its owner grant" NoOwnerGrant $ \root ->
            changing root $ \connection -> mapM_ (SQL.execute_ connection) ["PRAGMA foreign_keys = OFF", "DELETE FROM capability WHERE parent_id IS NULL"]
        ]
  where
    refused :: String -> ResetError -> (CollectionDirectory -> IO ()) -> TestTree
    refused name expected change = testCase name . withStoredFile $ \directory root -> do
        change root
        before <- contents directory
        resetOwner fixedBytes 0 root collection >>= assertRefused expected
        contents directory >>= assertSame before

    changing :: CollectionDirectory -> (Connection -> IO ()) -> IO ()
    changing root change = withExistingFile (collectionPath root collection) change >>= requireRight

------------------------------------------------------------------------
-- Assertions
------------------------------------------------------------------------

-- | Bearers can’t be shown, so that no message contains one.
requireReset :: Either ResetError Bearer -> IO Bearer
requireReset = requireRight

assertRefused :: ResetError -> Either ResetError Bearer -> Assertion
assertRefused = assertLeft

-- | The only grant is the one of a new owner with this bearer, and the file is intact.
assertReplaced :: Connection -> Bearer -> Assertion
assertReplaced stored bearer = do
    bearerCollection bearer @?= collection
    grants <- storedGrants stored
    case grants of
        [StoredGrant grant hash petname] ->
            (grant{grantId = rootIdentifier}, hash == bearerHash bearer, petname) @?= (storedGrant rootFixture, True, Nothing)
        _ -> assertFailure ("there are " <> show (length grants) <> " grants")
    SQL.query_ stored "SELECT count(*) FROM capability_permission" >>= (@?= [SQL.Only (length [minBound .. maxBound :: Permission])])
    SQL.query_ stored "PRAGMA integrity_check" >>= (@?= [SQL.Only ("ok" :: Text)])
    SQL.query_ stored "PRAGMA foreign_key_check" >>= (@?= ([] :: [[SQLData]]))
    assertAutocommit stored

-- | What the holder of a link could do.
operationsOf :: Bearer -> [(String, Connection -> IO UTCTime -> IO (Either StoreError ()))]
operationsOf bearer =
    [ ("description", \connection clock -> void <$> describeGrant connection bearer clock)
    , ("article", \connection clock -> void <$> readArticle connection bearer clock articleIdentifier)
    , ("links", \connection clock -> void <$> listLinks connection bearer clock)
    , ("read state", \connection clock -> void <$> changeReadState connection bearer clock articleIdentifier Read 0)
    , ("deletion", (`deleteCollection` bearer))
    ]

articleRows :: Connection -> IO [[[SQLData]]]
articleRows stored = mapM (SQL.query_ stored) ["SELECT rowid, * FROM article ORDER BY rowid", "SELECT * FROM article_tag"]
