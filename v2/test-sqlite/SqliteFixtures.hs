{- |
Module      : SqliteFixtures
Description : Shared database fixtures and SQLite test assertions

'withDirectory' supplies an empty collections directory, 'withEmptyDatabase' an empty file inside it and a configured connection, and 'withDatabase' also installs the initial collection schema.
They keep temporary files and connections within the test callback's lifetime.

A t'Holder' is a bearer text and the host it is presented to, and 'withPresented' runs an application function with the capabilities that the host yields for it, as the web server does.

Shared article and grant values, insertion helpers, result assertions, and bounded waits support the SQLite test groups.
'blockedUntil', 'commitWhileWaiting', and 'awaitBlocked' test how operations wait for the locks of other connections, 'awaitWaiting' how threads wait for each other, and 'failingOnSecondUse' interrupts a transaction after its first operation.
-}
module SqliteFixtures
    ( -- * Fixture values
      collection
    , otherCollection
    , collectionBytes
    , articleIdentifier
    , rootIdentifier
    , childIdentifier
    , articleFixture
    , rootFixture
    , childFixture
    , readRequest
    , fixedBytes
    , valid
    , replaceByte

      -- * Database setup
    , collectionFile
    , withDirectory
    , withEmptyDatabase
    , withEmptyDatabaseFor
    , withDatabase
    , insertArticle
    , selectArticles
    , insertGrant
    , insertGrants

      -- * Presented bearers
    , Holder (..)
    , hostAt
    , withPresented

      -- * Assertions and failures
    , requireRight
    , requireIssued
    , assertSame
    , assertLeft
    , await
    , assertAutocommit
    , CallbackFailure (..)
    , failingOnSecondUse
    , unexpectedCallback

      -- * Blocked operations
    , blockedUntil
    , commitWhileWaiting
    , awaitBlocked
    , awaitWaiting
    ) where

import Bluefin.Eff (Eff, type (<:))
import Bluefin.IO (effIO, runEff)
import Control.Concurrent (ThreadId, forkFinally, isEmptyMVar, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay, yield)
import Control.Exception (Exception, bracket, throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.ByteString qualified as ByteString
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Word (Word8)
import Database.SQLite.Simple (Connection (..), SQLData)
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3 qualified as SQLite
import Database.SQLite3.Direct qualified as Direct
import Eselsohr.Article
import Eselsohr.Capability
import Eselsohr.Id
import Eselsohr.Link (LinkRequest (..), LinkScope (..), mkLifetime)
import Eselsohr.Store (IssueResult (..), IssuedLink)
import Eselsohr.Store.Runtime (Presented, present, withHost)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.Runtime.Turns (newTurns)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Open
import Eselsohr.Store.SQLite.Schema
import Eselsohr.WebUrl (parseWebUrl)
import GHC.Conc (BlockReason (..), ThreadStatus (..), threadStatus)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, (@?=))

------------------------------------------------------------------------
-- Fixture values
------------------------------------------------------------------------

collection, otherCollection :: CollectionId
collection = valid (parseCollectionId "123e4567-e89b-42d3-a456-426614174000")
otherCollection = valid (parseCollectionId "123e4567-e89b-42d3-a456-426614174001")

collectionBytes :: ByteString.ByteString
collectionBytes = ByteString.pack [0x12, 0x3e, 0x45, 0x67, 0xe8, 0x9b, 0x42, 0xd3, 0xa4, 0x56, 0x42, 0x66, 0x14, 0x17, 0x40, 0x00]

articleIdentifier :: ArticleId
articleIdentifier = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174002")

rootIdentifier, childIdentifier :: CapabilityId
rootIdentifier = valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174003")
childIdentifier = valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174004")

articleFixture :: StoredArticle
articleFixture = StoredArticle (retag (valid (parseTags "haskell, functional programming")) article) 0
  where
    article = newArticle articleIdentifier (valid (mkTitle "A title")) (valid (parseWebUrl "https://example.com/")) (fromTimestamp 1234567)

rootFixture, childFixture :: StoredGrant
rootFixture = StoredGrant (GrantSnapshot rootIdentifier Nothing (WholeCollection collection) (Set.fromList [minBound .. maxBound]) Nothing 0) (ByteString.replicate 32 1) Nothing
childFixture = StoredGrant (GrantSnapshot childIdentifier (Just rootIdentifier) (OneArticle collection articleIdentifier) (Set.singleton ReadArticles) (Just (fromTimestamp (-1))) 1) (ByteString.replicate 32 2) (Just "phone")

-- | A link that reads the collection for seven days.
readRequest :: LinkRequest
readRequest = LinkRequest (Set.singleton ReadArticles) LinkToCollection (valid (mkLifetime 7)) Nothing

-- | A generator that returns the same bytes each time.
fixedBytes :: Int -> IO ByteString.ByteString
fixedBytes count = pure . ByteString.pack $ take count [0x20 ..]

-- | A value of a fixture, which a test can’t do without.
valid :: (Show e) => Either e a -> a
valid = either (error . show) id

replaceByte :: Int -> Word8 -> ByteString.ByteString -> ByteString.ByteString
replaceByte index byte input = ByteString.take index input <> ByteString.singleton byte <> ByteString.drop (index + 1) input

------------------------------------------------------------------------
-- Database setup
------------------------------------------------------------------------

-- | The path of a collection, which the tests write on their own instead of asking the Store.
collectionFile :: FilePath -> CollectionId -> FilePath
collectionFile directory owner = directory </> Text.unpack (renderCollectionId owner) <> ".sqlite"

-- | Supply an empty temporary directory, first with the path under which it was created.
withDirectory :: (FilePath -> CollectionDirectory -> IO a) -> IO a
withDirectory use = withSystemTempDirectory "eselsohr-sqlite" $ \directory -> do
    root <- requireRight =<< mkCollectionDirectory directory
    use directory root

withEmptyDatabase :: (FilePath -> CollectionDirectory -> Connection -> IO a) -> IO a
withEmptyDatabase = withEmptyDatabaseFor collection

withEmptyDatabaseFor :: CollectionId -> (FilePath -> CollectionDirectory -> Connection -> IO a) -> IO a
withEmptyDatabaseFor owner use = withDirectory $ \directory root -> do
    let path = collectionFile directory owner
    ByteString.writeFile path ByteString.empty

    requireRight =<< withExistingFile path (use path root)

withDatabase :: (Connection -> IO a) -> IO a
withDatabase use = withEmptyDatabase $ \_ _ connection -> do
    requireRight =<< initializeSchema connection collection
    use connection

-- | Store an article with its tags in one commit, because each one waits for the disk.
insertArticle :: Connection -> StoredArticle -> IO ()
insertArticle connection article = SQL.withSavepoint connection $ do
    row <- requireRight (toArticleRow article)
    SQL.execute connection "INSERT INTO article (id, title, title_folded, url, state, created_at, revision) VALUES (?, ?, ?, ?, ?, ?, ?)" row
    forM_ (tagList (articleTags (storedArticle article))) $ \tag ->
        SQL.execute connection "INSERT INTO article_tag (article_id, tag) VALUES (?, ?)" (rowArticleId row, renderTag tag)

-- | The start of a statement for t'ArticleRow's, which the tests write on their own instead of taking it from the Store.
selectArticles :: SQL.Query
selectArticles = "SELECT id, title, url, coalesce((SELECT group_concat(tag, ', ' ORDER BY tag) FROM article_tag WHERE article_id = article.id), ''), state, created_at, revision FROM article"

insertGrant :: Connection -> CollectionId -> StoredGrant -> IO ()
insertGrant connection owner grant = insertGrants connection owner [grant]

-- | Insert grants in one transaction, each after its parent.
insertGrants :: Connection -> CollectionId -> [StoredGrant] -> IO ()
insertGrants connection owner grants = do
    rows <- mapM (requireRight . toGrantRows owner) grants
    SQL.withSavepoint connection . forM_ rows $ \(row, permissions) -> do
        SQL.execute connection "INSERT INTO capability (id, token_hash, parent_id, scope_article_id, expires_at, depth, petname) VALUES (?, ?, ?, ?, ?, ?, ?)" row
        SQL.executeMany connection "INSERT INTO capability_permission (capability_id, permission) VALUES (?, ?)" permissions

------------------------------------------------------------------------
-- Presented bearers
------------------------------------------------------------------------

data Holder = Holder CollectionHost Text.Text

-- | A host for a directory in its place at a fixed time, with the generator 'fixedBytes'.
hostAt :: UTCTime -> CollectionDirectory -> IO CollectionHost
hostAt now directory = CollectionHost directory (pure True) (pure now) fixedBytes 5000 <$> newTurns 100 1000000

withPresented :: Holder -> (forall e es. (e <: es) => Presented e -> Eff es a) -> IO a
withPresented (Holder host bearer) use = runEff $ \io ->
    withHost io host $ \collections ->
        maybe (effIO io (assertFailure "the bearer is malformed")) use (present collections bearer)

------------------------------------------------------------------------
-- Assertions and failures
------------------------------------------------------------------------

requireRight :: (Show e) => Either e a -> IO a
requireRight = either (assertFailure . show) pure

requireIssued :: (Show e) => Either e IssueResult -> IO IssuedLink
requireIssued result =
    requireRight result >>= \case
        Issued link -> pure link
        ArticleMissing -> assertFailure "the article is missing"
        LinkLimitReached -> assertFailure "the limit is reached"

assertSame :: (Eq a) => a -> a -> Assertion
assertSame expected actual = assertBool "values differ" (expected == actual)

assertLeft :: (Eq e, Show e) => e -> Either e a -> Assertion
assertLeft expected = either (@?= expected) (const (assertFailure "unexpected success"))

await :: IO a -> IO a
await action = timeout 2000000 action >>= maybe (assertFailure "timed out") pure

-- | The connection has no open transaction.
assertAutocommit :: Connection -> Assertion
assertAutocommit connection = Direct.getAutoCommit (connectionHandle connection) >>= (@?= True)

data CallbackFailure = CallbackFailure deriving stock (Eq, Show)
instance Exception CallbackFailure

-- | A callback for an operation that should fail before it.
unexpectedCallback :: Connection -> IO ()
unexpectedCallback _ = assertFailure "callback ran"

-- | A clock with a fixed time that also runs the action when it is used for the second time.
failingOnSecondUse :: UTCTime -> IO () -> IO (IO UTCTime)
failingOnSecondUse instant action = do
    uses <- newIORef (0 :: Int)
    pure $ do
        use <- atomicModifyIORef' uses (\count -> (count + 1, count + 1))
        when (use == 2) action
        pure instant

------------------------------------------------------------------------
-- Blocked operations
------------------------------------------------------------------------

-- | Return once the thread waits for an 'MVar'.
awaitWaiting :: ThreadId -> IO ()
awaitWaiting thread = do
    status <- threadStatus thread
    unless (status == ThreadBlocked BlockedOnMVar) (yield >> awaitWaiting thread)

-- | Start an action that another connection blocks, check that it waits, and return its result after the release.
blockedUntil :: IO () -> IO a -> IO a
blockedUntil release action = do
    finished <- newEmptyMVar
    bracket (forkFinally action (putMVar finished)) killThread $ \_ -> do
        threadDelay 20000
        isEmptyMVar finished >>= assertBool "the action did not wait"
        release
        await (takeMVar finished) >>= either throwIO pure

{- | Commit while an action waits for the write lock of this connection.
Each attempt of the waiting action briefly takes a read lock, and a commit that meets it fails unless it waits too.
-}
commitWhileWaiting :: Connection -> IO ()
commitWhileWaiting connection = do
    SQL.execute_ connection "PRAGMA busy_timeout = 1000"
    SQL.execute_ connection "COMMIT"

-- | Wait until the connection can’t start to read because another one is about to commit or holds the database exclusively.
awaitBlocked :: Connection -> IO ()
awaitBlocked connection = await go
  where
    go = do
        blocked <- either ((== SQLite.ErrorBusy) . SQL.sqlError) (const False) <$> try probe
        unless blocked (threadDelay 1000 >> go)
    probe = SQL.query_ connection "PRAGMA main.schema_version" :: IO [[SQLData]]
