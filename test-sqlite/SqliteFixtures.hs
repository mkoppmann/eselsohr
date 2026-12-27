{- |
Module      : SqliteFixtures
Description : Shared database fixtures and SQLite test assertions

Most helpers keep their files and connections within the callback.
A t'Visitor' is a bearer text and the host it is presented to, and 'withPresented' runs an application function with the capabilities that the host yields for it, as the web server does.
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
    , ascendingBytes
    , valid
    , replaceByte

      -- * Paths
    , osPath
    , filePath
    , directoryOf
    , pathOf
    , withFileAt
    , databasePath

      -- * Database setup
    , collectionFile
    , withDirectory
    , withEmptyDatabase
    , withEmptyDatabaseFor
    , withDatabase
    , withDatabaseOf
    , withAnother
    , createSchema
    , insertArticle
    , selectArticles
    , selectGrants
    , storedArticles
    , dataVersion
    , insertGrant
    , insertGrants
    , withoutForeignKeys
    , replaceArticles

      -- * Presented bearers
    , Visitor (..)
    , hostAt
    , withPresented

      -- * Assertions and failures
    , requireJust
    , requireRight
    , requireIssued
    , requireUsable
    , assertSame
    , assertLeft
    , assertIOException
    , await
    , assertAutocommit
    , constraintViolated
    , assertEmpty
    , CallbackFailure (..)
    , unexpectedCallback

      -- * Blocked operations
    , waitFor
    , blockedUntil
    , againIfBusy
    , interleaved
    , overlapping
    , cancelledAfter
    , cancelledInside
    , commitWhileWaiting
    , awaitBlocked
    , awaitWaiting
    ) where

import Assertions (requireJust, requireRight, valid)
import Bluefin.Eff (Eff, type (<:))
import Bluefin.IO (effIO, runEff)
import Control.Concurrent (ThreadId, forkFinally, isEmptyMVar, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay, yield)
import Control.Exception (AsyncException (..), Exception (..), IOException, bracket, bracket_, throwIO, try)
import Control.Monad (forM_, forever, unless)
import Data.ByteString qualified as ByteString
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Int (Int64)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Word (Word8)
import Database (withImmediateTransaction, withSavepoint)
import Eselsohr.Article
import Eselsohr.Capability
import Eselsohr.Id
import Eselsohr.Link (LinkRequest (..), mkLifetime)
import Eselsohr.SQLite (Value)
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store (DescribedGrant (..), GrantDescription (..), GrantSummary, IssueResult (..), IssuedLink)
import Eselsohr.Store.Runtime (Presented, present, withHost)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.Runtime.Turns (newTurns)
import Eselsohr.Store.SQLite.Articles (StoreError (..))
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Open
import Eselsohr.Store.SQLite.Schema (installSchema)
import Eselsohr.Store.SQLite.Wait (Wait (..), commandWait)
import Eselsohr.WebUrl (parseWebUrl)
import GHC.Conc (BlockReason (..), ThreadStatus (..), threadStatus)
import GHC.Stack (HasCallStack)
import Paths (filePath, osPath)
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
rootFixture = StoredGrant (GrantSnapshot rootIdentifier Nothing WholeCollection (Set.fromList [minBound .. maxBound]) Nothing 0 Nothing Nothing) (ByteString.replicate 32 1) Nothing
childFixture = StoredGrant (GrantSnapshot childIdentifier (Just rootIdentifier) (OneArticle articleIdentifier) (Set.singleton ReadArticles) (Just (fromTimestamp (-1))) 1 Nothing Nothing) (ByteString.replicate 32 2) (Just "phone")

readRequest :: LinkRequest
readRequest = LinkRequest (Set.singleton ReadArticles) WholeCollection (valid (mkLifetime 7)) Nothing False Nothing

fixedBytes :: Int -> IO ByteString.ByteString
fixedBytes count = pure . ByteString.pack $ take count [0x20 ..]

-- | A generator whose bytes continue where the previous ones ended, so that a test recognizes each use.
ascendingBytes :: Word8 -> IO (Int -> IO ByteString.ByteString)
ascendingBytes initial = do
    next <- newIORef initial
    pure $ \count -> atomicModifyIORef' next (\start -> (start + fromIntegral count, ByteString.pack (take count (iterate (+ 1) start))))

replaceByte :: Int -> Word8 -> ByteString.ByteString -> ByteString.ByteString
replaceByte index byte input = ByteString.take index input <> ByteString.singleton byte <> ByteString.drop (index + 1) input

------------------------------------------------------------------------
-- Paths
------------------------------------------------------------------------

directoryOf :: CollectionDirectory -> FilePath
directoryOf = filePath . directoryPath

pathOf :: CollectionDirectory -> CollectionId -> FilePath
pathOf root = filePath . collectionPath root

withFileAt :: FilePath -> (Connection -> IO a) -> IO (Either OpenError a)
withFileAt = withExistingFile . osPath

-- | The path of the file that a connection has opened.
databasePath :: Connection -> IO FilePath
databasePath connection =
    SQL.query_ connection "PRAGMA database_list" >>= \case
        [_, SQL.Text "main", SQL.Text path] : _ -> pure (Text.unpack path)
        _ -> assertFailure "the connection has no file"

------------------------------------------------------------------------
-- Database setup
------------------------------------------------------------------------

-- | The path of a collection, which the tests write on their own instead of asking the Store.
collectionFile :: FilePath -> CollectionId -> FilePath
collectionFile directory owner = directory </> Text.unpack (renderCollectionId owner) <> ".sqlite"

-- | Supply an empty temporary directory twice, as the path under which it was created and as the value for the Store.
withDirectory :: (FilePath -> CollectionDirectory -> IO a) -> IO a
withDirectory use = withSystemTempDirectory "eselsohr-sqlite" $ \directory -> do
    root <- requireRight =<< mkCollectionDirectory (osPath directory)
    use directory root

withEmptyDatabase :: (FilePath -> CollectionDirectory -> Connection -> IO a) -> IO a
withEmptyDatabase = withEmptyDatabaseFor collection

withEmptyDatabaseFor :: CollectionId -> (FilePath -> CollectionDirectory -> Connection -> IO a) -> IO a
withEmptyDatabaseFor owner use = withDirectory $ \directory root -> do
    let path = collectionFile directory owner
    ByteString.writeFile path ByteString.empty

    requireRight =<< withFileAt path (use path root)

withDatabase :: (Connection -> IO a) -> IO a
withDatabase = withDatabaseOf (const (pure ()))

-- | Supply a collection in which the first action has stored something. Until then, nothing waits for the disk.
withDatabaseOf :: (Connection -> IO ()) -> (Connection -> IO a) -> IO a
withDatabaseOf store use = withEmptyDatabase $ \_ _ connection -> do
    SQL.execute_ connection "PRAGMA synchronous = OFF"
    createSchema connection collection
    store connection
    SQL.execute_ connection "PRAGMA synchronous = FULL"
    use connection

-- | Open the file of a connection once more.
withAnother :: (HasCallStack) => Connection -> (Connection -> IO a) -> IO a
withAnother connection use = databasePath connection >>= (`withFileAt` use) >>= requireRight

-- | Give an empty database the schema and the identity of a collection, but no grant.
createSchema :: Connection -> CollectionId -> IO ()
createSchema connection owner = withImmediateTransaction connection $ installSchema connection owner >>= (@?= True)

-- | Store an article with its tags in one commit, because each one waits for the disk.
insertArticle :: Connection -> StoredArticle -> IO ()
insertArticle connection article = withSavepoint connection $ do
    row <- requireRight (toArticleRow article)
    SQL.execute connection "INSERT INTO article (id, title, title_folded, url, state, created_at, revision) VALUES (?, ?, ?, ?, ?, ?, ?)" row
    forM_ (tagList (articleTags (storedArticle article))) $ \tag ->
        SQL.execute connection "INSERT INTO article_tag (article_id, tag) VALUES (?, ?)" (rowArticleId row, renderTag tag)

-- | The start of a statement for t'ArticleRow's, which the tests write on their own instead of taking it from the Store.
selectArticles :: SQL.Statement
selectArticles = "SELECT id, title, url, coalesce((SELECT group_concat(tag, ', ' ORDER BY tag) FROM article_tag WHERE article_id = article.id), ''), state, created_at, revision FROM article"

-- | The same for t'GrantRow's.
selectGrants :: SQL.Statement
selectGrants = "SELECT id, token_hash, parent_id, scope_article_id, expires_at, depth, petname, one_time, additions_left, (SELECT group_concat(permission, ' ') FROM capability_permission WHERE capability_id = capability.id) FROM capability"

-- | Every article, in the order in which they were stored.
storedArticles :: Connection -> IO [StoredArticle]
storedArticles connection = SQL.query_ connection (selectArticles <> " ORDER BY rowid") >>= mapM (requireRight . fromArticleRow)

-- | A value that changes when another connection has written to the file.
dataVersion :: Connection -> IO [SQL.Only Int64]
dataVersion connection = SQL.query_ connection "PRAGMA data_version"

insertGrant :: Connection -> StoredGrant -> IO ()
insertGrant connection grant = insertGrants connection [grant]

-- | Insert grants in one transaction, each after its parent.
insertGrants :: Connection -> [StoredGrant] -> IO ()
insertGrants connection grants = do
    rows <- mapM (requireRight . toGrantRow) grants
    withSavepoint connection . forM_ rows $ \row -> do
        SQL.execute connection "INSERT INTO capability (id, token_hash, parent_id, scope_article_id, expires_at, depth, petname, one_time, additions_left) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)" row
        SQL.executeMany connection "INSERT INTO capability_permission (capability_id, permission) VALUES (?, ?)" [(rowGrantId row, permission) | permission <- rowPermissions row]

-- | Change tables in a way that their references to other tables forbid.
withoutForeignKeys :: Connection -> IO a -> IO a
withoutForeignKeys connection = bracket_ (SQL.execute_ connection "PRAGMA foreign_keys = OFF") (SQL.execute_ connection "PRAGMA foreign_keys = ON")

-- | Replace the articles by the result of a query, in a table without constraints and indexes.
replaceArticles :: Connection -> SQL.Statement -> IO ()
replaceArticles connection articles = withoutForeignKeys connection $ do
    SQL.execute_ connection ("CREATE TABLE copy AS " <> articles)
    SQL.execute_ connection "DROP TABLE article"
    SQL.execute_ connection "ALTER TABLE copy RENAME TO article"

------------------------------------------------------------------------
-- Presented bearers
------------------------------------------------------------------------

data Visitor = Visitor CollectionHost Text.Text

-- | A host for a directory in its place, with the generator 'fixedBytes'.
hostAt :: UTCTime -> CollectionDirectory -> IO CollectionHost
hostAt now directory = CollectionHost directory (pure True) (pure now) fixedBytes 5000 <$> newTurns 100 1000000

withPresented :: Visitor -> (forall e es. (e <: es) => Presented e -> Eff es a) -> IO a
withPresented (Visitor host bearer) use = runEff $ \io ->
    withHost io host $ \collections ->
        maybe (effIO io (assertFailure "the bearer is malformed")) use (present collections bearer)

------------------------------------------------------------------------
-- Assertions and failures
------------------------------------------------------------------------

requireIssued :: (HasCallStack, Show e) => Either e IssueResult -> IO IssuedLink
requireIssued result =
    requireRight result >>= \case
        Issued link -> pure link
        ArticleMissing -> assertFailure "the article is missing"
        LinkLimitReached -> assertFailure "the limit is reached"

requireUsable :: (HasCallStack) => GrantDescription -> IO GrantSummary
requireUsable = \case
    UsableGrant described -> pure (describedGrant described)
    UnopenedGrant _ -> assertFailure "nobody has opened the link"

-- | Stored articles and grants can’t be shown, so this doesn’t show any values.
assertSame :: (HasCallStack, Eq a) => a -> a -> Assertion
assertSame expected actual = assertBool "values differ" (expected == actual)

assertLeft :: (HasCallStack, Eq e, Show e) => e -> Either e a -> Assertion
assertLeft expected = either (@?= expected) (const (assertFailure "unexpected success"))

assertIOException :: (HasCallStack) => IO a -> Assertion
assertIOException action = try @IOException action >>= either (const (pure ())) (const (assertFailure "unexpected success"))

await :: (HasCallStack) => IO a -> IO a
await action = timeout 2000000 action >>= maybe (assertFailure "timed out") pure

assertAutocommit :: (HasCallStack) => Connection -> Assertion
assertAutocommit connection = SQL.inTransaction connection >>= (@?= False)

constraintViolated :: SQL.ErrorKind
constraintViolated = SQL.Failed 19 -- SQLITE_CONSTRAINT

-- | Nothing was stored, and no transaction is open.
assertEmpty :: (HasCallStack) => Connection -> Assertion
assertEmpty connection = do
    assertAutocommit connection
    SQL.query_ connection "PRAGMA user_version" >>= (@?= [SQL.Only (0 :: Int)])
    SQL.query_ connection "SELECT count(*) FROM sqlite_schema" >>= (@?= [SQL.Only (0 :: Int)])

data CallbackFailure = CallbackFailure deriving stock (Eq, Show)
instance Exception CallbackFailure

unexpectedCallback :: (HasCallStack) => Connection -> IO ()
unexpectedCallback _ = assertFailure "callback ran"

------------------------------------------------------------------------
-- Blocked operations
------------------------------------------------------------------------

awaitWaiting :: ThreadId -> IO ()
awaitWaiting thread = do
    status <- threadStatus thread
    unless (status == ThreadBlocked BlockedOnMVar) (yield >> awaitWaiting thread)

-- | The wait of a command, but for this many seconds.
waitFor :: Double -> Wait
waitFor seconds = commandWait{waitSeconds = seconds}

-- | Start an action that another connection blocks, check that it waits, and return its result after the release.
blockedUntil :: (HasCallStack) => IO () -> IO a -> IO a
blockedUntil release action = do
    finished <- newEmptyMVar
    bracket (forkFinally action (putMVar finished)) killThread $ \_ -> do
        threadDelay 20000
        isEmptyMVar finished >>= assertBool "the action did not wait"
        release
        await (takeMVar finished) >>= either throwIO pure

{- | Repeat a request that gave up waiting, now that nothing blocks it anymore.
On a slow disk, a commit can take longer than a request waits.
-}
againIfBusy :: IO (Either StoreError a) -> Either StoreError a -> IO (Either StoreError a)
againIfBusy request = \case
    Left StoreBusy -> request
    result -> pure result

-- | Like 'overlapping', but repeat the second action if it gave up waiting.
interleaved :: (HasCallStack) => (IO () -> IO a) -> IO (Either StoreError b) -> IO (a, Either StoreError b)
interleaved first second = overlapping first second >>= traverse (againIfBusy second)

-- | Hold the first action where it runs the given one, for example at the clock inside its transaction, until the second one waits for it.
overlapping :: (HasCallStack) => (IO () -> IO a) -> IO b -> IO (a, b)
overlapping first second = do
    entered <- newEmptyMVar
    release <- newEmptyMVar
    finished <- newEmptyMVar
    bracket (forkFinally (first (putMVar entered () >> takeMVar release)) (putMVar finished)) killThread $ \_ -> do
        await (takeMVar entered)
        result <- blockedUntil (putMVar release ()) second
        (,result) <$> (await (takeMVar finished) >>= either throwIO pure)

-- | Cancel an action once the other one has returned, and check that it ends because of this.
cancelledAfter :: (HasCallStack) => IO () -> IO a -> Assertion
cancelledAfter ready action = do
    finished <- newEmptyMVar
    bracket (forkFinally action (putMVar finished)) killThread $ \worker -> do
        await ready
        killThread worker
        await (takeMVar finished) >>= either ((@?= Just ThreadKilled) . fromException) (const (assertFailure "the action was not cancelled"))

-- | Supply an action that never returns, and cancel the other one there.
cancelledInside :: (HasCallStack) => (IO b -> IO a) -> Assertion
cancelledInside action = do
    entered <- newEmptyMVar
    cancelledAfter (takeMVar entered) (action (putMVar entered () >> forever (threadDelay 1000000)))

{- | Commit while an action waits for the write lock of this connection.
Each attempt of the waiting action briefly takes a read lock, and a commit that meets it fails unless it waits too.
-}
commitWhileWaiting :: Connection -> IO ()
commitWhileWaiting connection = do
    SQL.execute_ connection "PRAGMA busy_timeout = 1000"
    SQL.execute_ connection "COMMIT"

-- | Wait until the connection can’t start to read because another one is about to commit or holds the database exclusively.
awaitBlocked :: (HasCallStack) => Connection -> IO ()
awaitBlocked connection = await go
  where
    go = do
        blocked <- either ((== SQL.Blocked) . SQL.errorKind) (const False) <$> try probe
        unless blocked (threadDelay 1000 >> go)
    probe = SQL.query_ connection "PRAGMA main.schema_version" :: IO [[Value]]
