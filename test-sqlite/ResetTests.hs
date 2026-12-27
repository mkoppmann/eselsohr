{- |
Module      : ResetTests
Description : Tests of replacing the owner grant of a collection

A generator that waits, throws, or removes the journal stops a reset in the middle of its transaction.
-}
module ResetTests (resetTests) where

import CollectionFiles
import Control.Exception (throwIO, try)
import Control.Monad (forM_, void, when)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Database.SQLite.Simple (Connection, SQLData)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Capability (GrantSnapshot (..), Permission (..), Scope (..))
import Eselsohr.Store (GrantSummary (..))
import Eselsohr.Store.SQLite.Articles (StoreError (..))
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, bearerHash, renderBearer)
import Eselsohr.Store.SQLite.Codec (StoredGrant (..))
import Eselsohr.Store.SQLite.Delete (deleteCollection)
import Eselsohr.Store.SQLite.Grants (describeGrant)
import Eselsohr.Store.SQLite.Holder (newHolder)
import Eselsohr.Store.SQLite.Open (OpenError (..))
import Eselsohr.Store.SQLite.Reset
import LinkTree
import SqliteFixtures
import System.Directory (removeFile)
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
        [ testCase "a new owner grant takes the place of all others, and the articles stay" . withStored $ \root stored -> do
            articles <- articleRows stored
            forM_ [1, 5] $ \number -> describeGrant (holderOf stored number) >>= requireRight
            bearer <- resetOwner fixedBytes (waitFor 0) root collection >>= requireRight

            assertReplaced stored bearer
            articleRows stored >>= assertSame articles
            forM_ [1, 5] $ \number -> forM_ (("deletion", deleteCollection) : everyRead <> everyWrite) $ \(name, operation) -> do
                result <- operation (holderOf stored number)
                (number, name, result) @?= (number, name, Left StoreDenied)
            grant <- describeGrant (newHolder stored bearer (pure instant)) >>= requireRight >>= requireUsable
            (summaryPermissions grant, summaryScope grant, summaryExpiresAt grant) @?= (everyPermission, WholeCollection, Nothing)
            deleteCollection (newHolder stored bearer (pure instant)) >>= (@?= Right ())
        , testCase "another reset ends the link of the one before" . withStored $ \root stored -> do
            let generator byte count = pure (ByteString.replicate count byte)
            first' <- resetOwner (generator 1) (waitFor 0) root collection >>= requireRight
            second <- resetOwner (generator 2) (waitFor 0) root collection >>= requireRight
            assertReplaced stored second
            describeGrant (newHolder stored first' (pure instant)) >>= (@?= Left StoreDenied) . void
        , testCase "the file contains the hash of the new bearer, but neither its secret nor the previous hashes and names" . withStored $ \root _ -> do
            let path = pathIn root
                previous = map storedTokenHash (toList grantTree) <> map encodeUtf8 ["Tablet", "Contributor"]
                contained values = (\file -> filter (`ByteString.isInfixOf` file) values) <$> ByteString.readFile path
            contained previous >>= (@?= previous)
            bearer <- resetOwner fixedBytes (waitFor 0) root collection >>= requireRight
            secret <- fixedBytes 32
            contained (bearerHash bearer : secret : encodeUtf8 (renderBearer bearer) : previous) >>= (@?= [bearerHash bearer])
        , testCase "it changes no file of another collection" . withCollections $ \root _ -> do
            before <- contents root
            _ <- resetOwner fixedBytes (waitFor 0) root collection >>= requireRight
            after <- contents root
            assertBool "nothing changed" (after /= before)
            let others = filter ((/= pathIn root) . fst)
            assertSame (others before) (others after)
        , testCase "malformed grants and those that refer to nothing are replaced too"
            $ forM_
                [ ["DELETE FROM capability_permission"]
                , ["UPDATE capability SET petname = '', id = zeroblob(16) WHERE parent_id IS NULL"]
                , ["UPDATE capability SET token_hash = zeroblob(32) WHERE parent_id IS NULL"]
                , ["UPDATE capability SET parent_id = (SELECT id FROM capability WHERE depth = 3) WHERE depth = 2 AND petname = 'Tablet'"]
                , ["UPDATE capability SET parent_id = zeroblob(16) WHERE depth = 3", "INSERT INTO capability_permission (capability_id, permission) VALUES (zeroblob(16), 'read')"]
                ]
            $ \damage -> withStored $ \root stored -> do
                withoutForeignKeys stored $ mapM_ (SQL.execute_ stored) damage
                resetOwner fixedBytes (waitFor 0) root collection >>= requireRight >>= assertReplaced stored
        ]

------------------------------------------------------------------------
-- Other connections
------------------------------------------------------------------------

orderTests :: TestTree
orderTests =
    testGroup
        "Order with other operations"
        [ testCase "writes that wait for a reset are denied" $
            forM_ everyWrite $ \(name, write) -> withStored $ \root stored -> do
                (reset, written) <- interleaved (\hold -> resetOwner (holding hold) (waitFor 0) root collection) (write (holderOf stored 5))
                (name, written) @?= (name, Left StoreDenied)
                requireRight reset >>= assertReplaced stored
        , testCase "writes that began before a reset finish, and it replaces the links that they stored" $
            forM_ everyWrite $ \(name, write) -> withStored $ \root stored -> do
                (written, reset) <- overlapping (write . pausedBy (holderOf stored 5)) (resetOwner fixedBytes (waitFor 2) root collection)
                (name, written) @?= (name, Right ())
                requireRight reset >>= assertReplaced stored
        , testCase "reads see the previous grants until the reset commits" . withStored $ \root stored -> do
            let readBeside count = do
                    when (count == 32) $ storedGrants stored >>= assertSame (toList grantTree)
                    fixedBytes count
            resetOwner readBeside (waitFor 0) root collection >>= requireRight >>= assertReplaced stored
        , testCase "it waits longer than a request, whatever the lock is" $
            forM_ ["BEGIN EXCLUSIVE", "BEGIN IMMEDIATE"] $ \begin -> withStored $ \root stored ->
                withLongLock stored begin (resetOwner fixedBytes (waitFor 5) root collection) >>= requireRight >>= assertReplaced stored
        ]
  where
    -- The second use of the generator comes after the previous grants were deleted.
    holding hold count = when (count == 32) hold >> fixedBytes count

------------------------------------------------------------------------
-- Failures
------------------------------------------------------------------------

failureTests :: TestTree
failureTests =
    testGroup
        "Failures"
        [ testCase "an interrupted reset keeps every grant" . withStoredFile $ \root -> do
            before <- contents root
            uses <- newIORef (0 :: Int)
            let interrupted count = do
                    use <- atomicModifyIORef' uses (\earlier -> (earlier + 1, earlier + 1))
                    when (use == 2) $ do
                        during <- contents root
                        assertBool "nothing was written yet" (map fst during /= map fst before)
                        throwIO CallbackFailure
                    fixedBytes count
            outcome <- try (resetOwner interrupted (waitFor 0) root collection)
            either (@?= CallbackFailure) (const (assertFailure "the reset was not interrupted")) outcome
            contents root >>= assertSame before
        , testCase "a generator with too few bytes keeps every grant" . withStoredFile $ \root ->
            keepingFiles root . forM_ [16, 32] $ \short ->
                assertIOException (resetOwner (\count -> fixedBytes (if count == short then count - 1 else count)) (waitFor 0) root collection)
        , testCase "an error at the end of the commit leaves only the new grant, and another reset succeeds" . withStored $ \root stored -> do
            -- Removing the journal is the last step of a commit.
            let withoutJournal count = do
                    when (count == 32) $ removeFile (pathIn root <> "-journal")
                    fixedBytes count
            resetOwner withoutJournal (waitFor 0) root collection >>= assertLeft Unconfirmed
            remaining <- storedGrants stored
            map (grantParentId . storedGrant) remaining @?= [Nothing]
            describeGrant (holderOf stored 1) >>= (@?= Left StoreDenied) . void

            resetOwner (pure . (`ByteString.replicate` 3)) (waitFor 0) root collection >>= requireRight >>= assertReplaced stored
        , testCase "a commit that a lasting read blocks keeps every grant" . withStored $ \root stored -> do
            SQL.execute_ stored "BEGIN DEFERRED"
            storedGrants stored >>= assertSame (toList grantTree)
            -- The commit doesn’t wait as long as the start would.
            await (resetOwner fixedBytes (waitFor 5) root collection) >>= assertLeft (Unopened Busy)
            SQL.execute_ stored "ROLLBACK"
            storedGrants stored >>= assertSame (toList grantTree)
        , testCase "a collection that stays blocked is unchanged" . withStored $ \root stored ->
            keepingFiles root . forM_ ["BEGIN EXCLUSIVE", "BEGIN IMMEDIATE"] $ \begin -> do
                SQL.execute_ stored begin
                resetOwner fixedBytes (waitFor 0.1) root collection >>= assertLeft (Unopened Busy)
                SQL.execute_ stored "ROLLBACK"
        , refused "a missing collection" (Unopened Missing) removeFile
        , refused "a collection with another identity" (Unopened InvalidMetadata) (setIdentity otherCollection)
        , refused "a newer schema version" (Unopened UnsupportedSchema) (change ["PRAGMA user_version = 2"])
        , refused "a write-ahead log" NotStored (change ["PRAGMA journal_mode = WAL"])
        , refused "a deleted collection" NoOwnerGrant deleteStored
        , refused "a collection that lost its owner grant" NoOwnerGrant (change ["DELETE FROM capability WHERE parent_id IS NULL"])
        ]
  where
    refused :: String -> ResetError -> (FilePath -> IO ()) -> TestTree
    refused name expected prepare = testCase name . withStoredFile $ \root -> do
        prepare (pathIn root)
        keepingFiles root (resetOwner fixedBytes (waitFor 0) root collection) >>= assertLeft expected

------------------------------------------------------------------------
-- Assertions
------------------------------------------------------------------------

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

articleRows :: Connection -> IO [[[SQLData]]]
articleRows stored = mapM (SQL.query_ stored) ["SELECT rowid, * FROM article ORDER BY rowid", "SELECT * FROM article_tag"]
