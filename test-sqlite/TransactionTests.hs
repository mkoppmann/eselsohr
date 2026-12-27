{- |
Module      : TransactionTests
Description : Tests of the transactions in which every operation runs

All operations share the code that starts and ends their transactions, so most tests here use one read and one edit, and the others try every change.
They store the links of 'grantTree', but link 5 is a one-time link that nobody has opened yet.
-}
module TransactionTests (transactionTests) where

import Control.Exception (MaskingState (..), bracket_, getMaskingState, mask_, throwIO, try)
import Control.Monad (forM_, void)
import Data.ByteString qualified as ByteString
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Database.SQLite.Simple (Connection (..), Only (..), SQLData)
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3.Direct qualified as Direct
import Eselsohr.Article (Change (..), mkTitle, noTags)
import Eselsohr.Capability (OneTime (..))
import Eselsohr.Link (OpeningValue (..))
import Eselsohr.Store.SQLite.Articles
import Eselsohr.Store.SQLite.Codec (StoredArticle (..), StoredGrant)
import Eselsohr.Store.SQLite.Delete (deleteCollection)
import Eselsohr.Store.SQLite.Descendants (revokeLink)
import Eselsohr.Store.SQLite.Holder (Holder (..))
import Eselsohr.Store.SQLite.Links (openLink)
import LinkTree
import SqliteFixtures
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))

transactionTests :: TestTree
transactionTests = testGroup "Transactions" [changeTests, settingTests, waitTests, failureTests]

-- | Every operation that writes, with the number of a link that may carry it out.
everyChange :: [(String, Int, Holder -> IO (Either StoreError ()))]
everyChange =
    [(name, 2, change) | (name, change) <- everyWrite]
        <> [ ("revocation of a stored link", 2, (`revokeLink` identifierOf 3))
           , ("deletion of a missing article", 2, (`deleteArticle` newIdentifier))
           , ("opening", 5, fmap void . (`openLink` OpeningValue (ByteString.replicate 32 7)))
           , ("deletion of the collection", 1, deleteCollection)
           ]

------------------------------------------------------------------------
-- Changes
------------------------------------------------------------------------

changeTests :: TestTree
changeTests =
    testGroup
        "a change is stored if nothing prevents it"
        [ testCase name . withStored $ \connection -> do
            change (holderOf connection number) >>= (@?= Right ())
            unchanged <- (==) (grants, bothArticles) <$> ((,) <$> storedGrants connection <*> storedArticles connection)
            unchanged @?= "missing" `isInfixOf` name
        | (name, number, change) <- everyChange
        ]

------------------------------------------------------------------------
-- Settings of the connection
------------------------------------------------------------------------

settingTests :: TestTree
settingTests =
    testGroup
        "Settings"
        [ testCase "a write is durable and overwrites deleted content, whatever the connection was set to" . withStored $ \connection -> do
            mapM_ (SQL.execute_ connection) ["PRAGMA synchronous = OFF", "PRAGMA secure_delete = OFF"]
            write (holderOf connection 2){holderClock = instant <$ (writeSettings connection >>= (@?= [3, 1]))} >>= (@?= Right ())
        , testCase "a transaction that has already begun is refused and stays as it is" $
            forM_ [readStored, write] $ \operation -> withStored $ \connection -> do
                mapM_ (SQL.execute_ connection) otherSettings
                bracket_ (SQL.execute_ connection "BEGIN IMMEDIATE") (SQL.execute_ connection "ROLLBACK") $ do
                    SQL.execute_ connection "UPDATE article SET revision = 21"
                    operation (holderOf connection 2) >>= (@?= Left StoreTransactionActive)
                    Direct.getAutoCommit (connectionHandle connection) >>= (@?= False)
                    SQL.query_ connection "SELECT DISTINCT revision FROM article" >>= (@?= [Only (21 :: Int64)])
                writeSettings connection >>= (@?= [2, 0])
        , testCase "a connection with other settings is refused and stays as it is"
            $ forM_
                ( [(operation, setting) | operation <- [readStored, write], setting <- ["foreign_keys = OFF", "trusted_schema = ON", "busy_timeout = 1", "journal_mode = OFF"]]
                    <> [(write, "journal_mode = " <> mode) | mode <- ["TRUNCATE", "PERSIST", "MEMORY", "WAL"]]
                )
            $ \(operation, setting) -> withStored $ \connection -> do
                mapM_ (SQL.execute_ connection) otherSettings
                void (SQL.query_ connection ("PRAGMA " <> setting) :: IO [[SQLData]])
                before <- journalMode connection
                operation (holderOf connection 2) >>= (@?= Left StoreFault)
                journalMode connection >>= (@?= before)
                writeSettings connection >>= (@?= [2, 0])
                assertUnchanged connection
        , testCase "an operation runs with the masking state of its caller" . withStored $ \connection ->
            forM_ [readStored, write] $ \operation -> do
                let holding state = (holderOf connection 2){holderClock = instant <$ (getMaskingState >>= (@?= state))}
                operation (holding Unmasked) >>= (@?= Right ())
                mask_ (operation (holding MaskedInterruptible)) >>= (@?= Right ())
        ]
  where
    otherSettings = ["PRAGMA synchronous = FULL", "PRAGMA secure_delete = OFF"]
    writeSettings connection = (<>) <$> number connection "PRAGMA synchronous" <*> number connection "PRAGMA secure_delete"
    number connection setting = map fromOnly <$> SQL.query_ connection setting :: IO [Int64]
    journalMode connection = SQL.query_ connection "PRAGMA journal_mode" :: IO [Only Text]

------------------------------------------------------------------------
-- Waiting for other connections
------------------------------------------------------------------------

waitTests :: TestTree
waitTests =
    testGroup
        "Waiting"
        [ testCase "a read waits for a commit and sees its changes" . withStored $ \connection ->
            withAnother connection $ \writer -> do
                mapM_ (SQL.execute_ writer) ["BEGIN EXCLUSIVE", "UPDATE article SET revision = 42"]
                blockedUntil (SQL.execute_ writer "COMMIT") (readArticle (holderOf connection 2) articleIdentifier) >>= assertSame (Right (Just articleFixture{storedRevision = 42}))
        , testCase "the first read of a connection waits as well" . withStored $ \connection -> do
            SQL.execute_ connection "BEGIN EXCLUSIVE"
            withAnother connection (\other -> blockedUntil (SQL.execute_ connection "ROLLBACK") (readStored (holderOf other 2))) >>= (@?= Right ())
        , testCase "a lasting lock makes an operation busy without a transaction" $
            forM_ [("BEGIN EXCLUSIVE", readStored), ("BEGIN IMMEDIATE", write)] $ \(begin, operation) -> withStored $ \connection ->
                withAnother connection $ \writer -> do
                    SQL.execute_ writer begin
                    await (operation (holderOf connection 2)) >>= (@?= Left StoreBusy)
                    SQL.execute_ writer "ROLLBACK"
                    assertUnchanged connection
        , testCase "a commit waits for the reads in progress and admits no new ones" . withStored $ \connection ->
            withAnother connection $ \reader -> do
                SQL.execute_ reader "BEGIN DEFERRED"
                assertStored reader
                let release = do
                        withAnother connection awaitBlocked
                        assertStored reader
                        SQL.execute_ reader "ROLLBACK"
                blockedUntil release (deleteCollection (holderOf connection 1)) >>= (@?= Right ())
                storedArticles reader >>= assertSame []
        , testGroup
            "a change is denied if its link expires while it waits"
            [ testCase name . withStored $ \connection -> do
                now <- newIORef instant
                withAnother connection $ \writer -> do
                    SQL.execute_ writer "BEGIN IMMEDIATE"
                    let release = writeIORef now (later 90) >> SQL.execute_ writer "ROLLBACK"
                    blockedUntil release (change (holderOf connection number){holderClock = readIORef now}) >>= (@?= Left StoreDenied)
                assertUnchanged connection
            | (name, number, change) <- everyChange
            , number /= 1 -- The link of the owner never expires.
            ]
        ]

------------------------------------------------------------------------
-- Failures
------------------------------------------------------------------------

failureTests :: TestTree
failureTests =
    testGroup
        "Failures"
        [ testGroup "a change that a lasting read keeps from its commit is not stored" . forEveryChange $ \connection change ->
            reading connection $ await change >>= (@?= Left StoreBusy)
        , testGroup "a change that is cancelled while its commit waits is not stored" . forEveryChange $ \connection change ->
            -- New reads are only kept out after all rows have been written and the commit waits.
            reading connection . withAnother connection $ \observer -> cancelledAfter (awaitBlocked observer) change
        , testCase "an operation that is cancelled while it waits for its start has no transaction" . withStored $ \connection ->
            withAnother connection $ \writer -> do
                SQL.execute_ writer "BEGIN IMMEDIATE"
                timeout 50000 (write (holderOf connection 2)) >>= (@?= Nothing)
                assertAutocommit connection
                SQL.execute_ writer "ROLLBACK"
                assertReleased connection
        , testCase "a failure after the first statement of a change restores what it changed" $
            forM_ ["ABORT", "FAIL", "ROLLBACK"] $ \failure -> withStored $ \connection -> do
                SQL.execute_ connection ("CREATE TRIGGER failing BEFORE DELETE ON article_tag BEGIN SELECT RAISE(" <> failure <> ", 'failed'); END")
                editArticle (holderOf connection 2) articleIdentifier newContents 0 >>= (@?= Left StoreFault)
                assertUnchanged connection
        , testCase "an exception after a change restores it and propagates" . withStored $ \connection -> do
            clock <- failingOnSecondUse instant (throwIO CallbackFailure)
            let action = do
                    _ <- checkEdit articleIdentifier newContents 0 >>= writeEdit
                    void (checkEdit articleIdentifier newContents 1)
            try (runWriteTransaction (holderOf connection 2){holderClock = clock} action) >>= (@?= Left CallbackFailure)
            assertUnchanged connection
        , testCase "an exception or a cancellation inside an operation ends its transaction" $
            forM_ [readStored, write] $ \operation -> withStored $ \connection -> do
                try (operation (holderOf connection 2){holderClock = throwIO CallbackFailure}) >>= (@?= Left CallbackFailure)
                assertUnchangedAndReleased connection
                cancelledInside (\clock -> operation (holderOf connection 2){holderClock = clock})
                assertUnchangedAndReleased connection
        ]
  where
    forEveryChange :: (Connection -> IO (Either StoreError ()) -> Assertion) -> [TestTree]
    forEveryChange use =
        [ testCase name . withStored $ \connection -> do
            use connection (change (holderOf connection number))
            assertUnchangedAndReleased connection
        | (name, number, change) <- everyChange
        ]
    reading :: Connection -> Assertion -> Assertion
    reading connection during = withAnother connection $ \reader -> do
        SQL.execute_ reader "BEGIN DEFERRED"
        assertStored reader
        during
        SQL.execute_ reader "ROLLBACK"

------------------------------------------------------------------------
-- Fixtures and assertions
------------------------------------------------------------------------

grants :: [StoredGrant]
grants = treeWith (Just Unopened) 5

withStored :: (Connection -> IO a) -> IO a
withStored = withGrants grants

readStored, write :: Holder -> IO (Either StoreError ())
readStored holder = void <$> readArticle holder articleIdentifier
write holder = void <$> editArticle holder articleIdentifier newContents 0

newContents :: NonEmpty Change
newContents = NewTitle (valid (mkTitle "Another title")) :| [NewTags noTags]

assertUnchanged :: Connection -> Assertion
assertUnchanged connection = assertStored connection >> assertAutocommit connection

assertStored :: Connection -> Assertion
assertStored connection = do
    storedGrants connection >>= assertSame grants
    storedArticles connection >>= assertSame bothArticles

-- | Nothing has changed, and another connection can write.
assertUnchangedAndReleased :: Connection -> Assertion
assertUnchangedAndReleased connection = do
    assertUnchanged connection
    assertReleased connection

assertReleased :: Connection -> Assertion
assertReleased connection = withAnother connection $ \other -> SQL.withImmediateTransaction other (assertStored other)
