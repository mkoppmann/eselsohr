{- |
Module      : Eselsohr.Store.SQLite.Open
Description : Opening existing collection databases

A t'CollectionDirectory' identifies an existing directory resolved by 'mkCollectionDirectory', whose path is 'directoryPath', 'collectionPath' names the file of a collection inside it, and 'storedCollections' lists all collections that have one.
'withExistingCollection' opens the file named by a collection identifier, configures its connection, and checks its stored identity and schema version before invoking the callback.
'withPatience' does the same with another wait.
'withLockedCollection' does the same under one read lock, which it keeps until the callback has ended.
'storedIdentity' reads this identity from a database whose collection isn’t known yet.
'recoverCollection' checks nothing of this, and only makes sure that SQLite needs no journal of the file anymore and that no other connection uses it.
Opening does not create or initialize missing databases; a missing collection file is reported as 'Missing', while links, other file types, and other filesystem failures are 'Unavailable'.

'withExistingFile' provides the same connection setup and cleanup for a literal absolute path, without the collection identity check.
Its connections have no busy timeout, because SQLite would sleep in a foreign call, which occupies an operating system thread and can’t be cancelled.
'whileBlocked' waits in Haskell instead; opening and the transactions use it before they report a collection as busy.
Callbacks must finish their statements and leave connection closure to the opening function.
The type t'Connection' is exported without its constructor, for the signatures of callers that don’t depend on @sqlite-simple@.
-}
module Eselsohr.Store.SQLite.Open
    ( -- * Collection opening
      CollectionDirectory
    , OpenError (..)
    , mkCollectionDirectory
    , directoryPath
    , collectionPath
    , storedCollections
    , withExistingCollection
    , withPatience
    , withLockedCollection
    , recoverCollection
    , Connection
    , checkCollection
    , storedIdentity

      -- * Connection setup
    , withExistingFile

      -- * Waiting for locks
    , Wait (..)
    , whileBlocked
    , requestWait
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, SomeException, catch, mask, throwIO, try)
import Control.Monad (join, unless)
import Data.Bifunctor (first)
import Data.IORef (newIORef)
import Data.Maybe (mapMaybe)
import Data.Text qualified as Text
import Database.SQLite.Simple (Connection (..), SQLData (..))
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3 qualified as SQLite
import Eselsohr.Id (CollectionId, parseCollectionId, renderCollectionId)
import Eselsohr.Store.SQLite.Codec (catchConversionErrors, fromCollectionBytes)
import Eselsohr.Store.SQLite.Schema qualified as Schema
import GHC.Clock (getMonotonicTime)
import System.Directory (canonicalizePath, listDirectory, makeAbsolute)
import System.FilePath (isAbsolute, (</>))
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (fileAccess, getSymbolicLinkStatus, isDirectory, isRegularFile)

------------------------------------------------------------------------
-- Collection opening
------------------------------------------------------------------------

newtype CollectionDirectory = CollectionDirectory FilePath

data OpenError = Missing | Unavailable | InvalidMetadata | UnsupportedSchema | Busy | DatabaseFault
    deriving stock (Eq, Show)

-- | Resolve an existing collections directory once; opening never creates it.
mkCollectionDirectory :: FilePath -> IO (Either OpenError CollectionDirectory)
mkCollectionDirectory input
    | not (validPath input) = pure (Left Unavailable)
    | otherwise = filesystemCheck $ do
        root <- makeAbsolute input >>= canonicalizePath
        status <- getSymbolicLinkStatus root
        pure $ if isDirectory status then Right (CollectionDirectory root) else Left Unavailable

-- | The absolute path without links.
directoryPath :: CollectionDirectory -> FilePath
directoryPath (CollectionDirectory root) = root

-- | The absolute path @\<collection\>.sqlite@ inside the directory.
collectionPath :: CollectionDirectory -> CollectionId -> FilePath
collectionPath directory collection = directoryPath directory </> Text.unpack (renderCollectionId collection) <> ".sqlite"

-- | The collections whose names are those of files in the directory. Nothing looks at these files, so they can be damaged or something else.
storedCollections :: CollectionDirectory -> IO (Either OpenError [CollectionId])
storedCollections directory = filesystemCheck (Right . mapMaybe collectionOf <$> listDirectory (directoryPath directory))
  where
    collectionOf name = Text.stripSuffix ".sqlite" (Text.pack name) >>= either (const Nothing) Just . parseCollectionId

withExistingCollection :: CollectionDirectory -> CollectionId -> (Connection -> IO a) -> IO (Either OpenError a)
withExistingCollection = withPatience requestWait

-- | Open a collection, and wait this long for a connection that keeps it from being read.
withPatience :: Wait -> CollectionDirectory -> CollectionId -> (Connection -> IO a) -> IO (Either OpenError a)
withPatience wait directory collection = withCheckedFile (collectionPath directory collection) $ \connection ->
    whileBlocked wait (== Left Busy) (checkCollection connection collection)

{- | Open a collection for a callback that only reads, and keep the read lock of the checks until it has ended.
This doesn’t wait for the lock, so the caller can repeat it without holding one in between.
Beside writes that follow each other closely, one moment in which the collection is free is then enough.
-}
withLockedCollection :: CollectionDirectory -> CollectionId -> (Connection -> IO a) -> IO (Either OpenError a)
withLockedCollection directory collection = withCheckedFile (collectionPath directory collection) $ \connection -> do
    -- The first query of the transaction takes the lock, and closing the connection releases it.
    begun <- databaseCheck (SQL.execute_ connection "BEGIN DEFERRED")
    case begun of
        Left err -> pure (Left err)
        Right () -> checkCollection connection collection

{- | Let SQLite undo an interrupted transaction and look at the result, for a caller that replaces or removes the file afterward.
Another connection that reads or writes makes this fail with 'Busy', without a wait.
A write-ahead log is moved into the file, and its other connections are noticed even while they are idle.
If SQLite takes the file for damaged or for something else, the result is 'InvalidMetadata', but some damage goes unnoticed.
A file that the process can’t write is 'Unavailable', because SQLite would open it only for reading and not lock it alone.
-}
recoverCollection :: CollectionDirectory -> CollectionId -> (Connection -> IO a) -> IO (Either OpenError a)
recoverCollection directory collection = withCheckedFile path lockWritable
  where
    path = collectionPath directory collection
    lockWritable connection = do
        writable <- try @IOException (fileAccess path False True False)
        if writable == Right True then lockAlone connection else pure (Left Unavailable)
    -- With the usual locking mode, SQLite would ignore the readers of a write-ahead log.
    lockAlone connection = databaseCheck $ do
        _ <- SQL.query_ connection "PRAGMA main.locking_mode = EXCLUSIVE" :: IO [[SQLData]]
        SQL.execute_ connection "BEGIN EXCLUSIVE"
        SQL.execute_ connection "ROLLBACK"
        -- Closing the connection would do this too, but without reporting a failure.
        _ <- SQL.query_ connection "PRAGMA main.wal_checkpoint(TRUNCATE)" :: IO [[SQLData]]
        pure ()

withCheckedFile :: FilePath -> (Connection -> IO (Either OpenError ())) -> (Connection -> IO a) -> IO (Either OpenError a)
withCheckedFile path check use = do
    regular <- checkCollectionFile path
    case regular of
        Left err -> pure (Left err)
        Right () -> fmap join . withExistingFile path $ \connection -> do
            checked <- check connection
            case checked of
                Left err -> pure (Left err)
                Right () -> Right <$> use connection

-- | Require a regular file at the collection path, distinguishing a missing file from other failures.
checkCollectionFile :: FilePath -> IO (Either OpenError ())
checkCollectionFile path = check `catch` (pure . Left . classify)
  where
    check = do
        status <- getSymbolicLinkStatus path
        pure $ if isRegularFile status then Right () else Left Unavailable
    classify exception = if isDoesNotExistError exception then Missing else Unavailable

checkCollection :: Connection -> CollectionId -> IO (Either OpenError ())
checkCollection connection collection = do
    identity <- checkIdentity connection collection
    case identity of
        Left err -> pure (Left err)
        Right () -> do
            version <- Schema.checkSchemaVersion connection
            pure (first schemaError version)

schemaError :: Schema.SchemaError -> OpenError
schemaError = \case
    Schema.UnsupportedVersion -> UnsupportedSchema
    Schema.SchemaBusy -> Busy
    _ -> DatabaseFault

------------------------------------------------------------------------
-- Connection setup
------------------------------------------------------------------------

{- | Open an existing file for the callback and close the connection afterwards.
The absolute path is literal even when SQLite has URI filenames enabled globally.
Callbacks must finalize their statements and must not close or retain the connection.
SQLite may fall back to a read-only connection when read-write opening is unavailable.
-}
withExistingFile :: FilePath -> (Connection -> IO a) -> IO (Either OpenError a)
withExistingFile path use
    | not (isAbsolute path && validPath path) = pure (Left Unavailable)
    | otherwise = mask $ \restore -> do
        acquired <- openConnection path
        case acquired of
            Left err -> pure (Left err)
            Right connection -> do
                outcome <- try @SomeException $ restore (useConfiguredConnection connection use)
                closeConnection connection outcome

openConnection :: FilePath -> IO (Either OpenError Connection)
openConnection path = databaseCheck $ do
    counter <- newIORef 0
    database <- SQLite.open2 (Text.pack path) [SQLite.SQLOpenReadWrite, SQLite.SQLOpenPrivateCache, SQLite.SQLOpenNoFollow] SQLite.SQLVFSDefault
    pure (Connection database counter)

useConfiguredConnection :: Connection -> (Connection -> IO a) -> IO (Either OpenError a)
useConfiguredConnection connection use = do
    configured <- configure connection
    case configured of
        Left err -> pure (Left err)
        Right () -> Right <$> use connection

closeConnection :: Connection -> Either SomeException (Either OpenError a) -> IO (Either OpenError a)
closeConnection connection outcome = do
    closed <- databaseCheck (SQL.close connection)
    case outcome of
        Left exception -> throwIO exception
        Right (Left err) -> pure (Left err)
        Right (Right value) -> pure (value <$ closed)

-- | Without the setting for temporary data, sorting a large collection would need a writable directory for a temporary file.
configure :: Connection -> IO (Either OpenError ())
configure connection = fmap join . databaseCheck $ do
    SQL.execute_ connection "PRAGMA foreign_keys = ON"
    SQL.execute_ connection "PRAGMA trusted_schema = OFF"
    SQL.execute_ connection "PRAGMA busy_timeout = 0"
    SQL.execute_ connection "PRAGMA temp_store = MEMORY"

    foreignKeys <- SQL.query_ connection "PRAGMA foreign_keys"
    trustedSchema <- SQL.query_ connection "PRAGMA trusted_schema"
    busyTimeout <- SQL.query_ connection "PRAGMA busy_timeout"
    temporaryStore <- SQL.query_ connection "PRAGMA temp_store"
    pure (validateSettings foreignKeys trustedSchema busyTimeout temporaryStore)

validateSettings :: [[SQLData]] -> [[SQLData]] -> [[SQLData]] -> [[SQLData]] -> Either OpenError ()
validateSettings [[SQLInteger 1]] [[SQLInteger 0]] [[SQLInteger 0]] [[SQLInteger 2]] = Right ()
validateSettings _ _ _ _ = Left DatabaseFault

------------------------------------------------------------------------
-- Opening checks
------------------------------------------------------------------------

checkIdentity :: Connection -> CollectionId -> IO (Either OpenError ())
checkIdentity connection expected = do
    result <- storedIdentity connection
    pure $ case result of
        Left err -> Left err
        Right stored -> unless (stored == expected) (Left InvalidMetadata)

storedIdentity :: Connection -> IO (Either OpenError CollectionId)
storedIdentity connection = do
    result <- databaseCheck . catchConversionErrors $ readIdentity connection
    pure $ case result of
        Left err -> Left err
        Right (Left _) -> Left InvalidMetadata
        Right (Right rows) -> decodeIdentity rows

readIdentity :: Connection -> IO [[SQLData]]
readIdentity connection = do
    objects <- SQL.query_ connection "SELECT type FROM sqlite_schema WHERE name = 'collection_meta'"
    if objects /= [[SQLText "table"]]
        then pure []
        else
            SQL.query_ connection "SELECT singleton, collection_id FROM collection_meta LIMIT 2" `catch` \exception ->
                if SQLite.sqlError exception == SQLite.ErrorError then pure [] else throwIO exception

decodeIdentity :: [[SQLData]] -> Either OpenError CollectionId
decodeIdentity [[SQLInteger 1, SQLBlob bytes]] = first (const InvalidMetadata) (fromCollectionBytes bytes)
decodeIdentity _ = Left InvalidMetadata

validPath :: FilePath -> Bool
validPath path = not (null path) && all (\c -> c /= '\0' && (c < '\xD800' || c > '\xDFFF')) path

filesystemCheck :: IO (Either OpenError a) -> IO (Either OpenError a)
filesystemCheck action = action `catch` \(_ :: IOException) -> pure (Left Unavailable)

databaseCheck :: IO a -> IO (Either OpenError a)
databaseCheck action = (Right <$> action) `catch` \exception -> pure . Left . classify $ SQLite.sqlError exception
  where
    classify = \case
        SQLite.ErrorBusy -> Busy
        SQLite.ErrorLocked -> Busy
        SQLite.ErrorCan'tOpen -> Unavailable
        SQLite.ErrorNotADatabase -> InvalidMetadata
        SQLite.ErrorCorrupt -> InvalidMetadata
        _ -> DatabaseFault

------------------------------------------------------------------------
-- Waiting for locks
------------------------------------------------------------------------

-- | How long to wait for a lock.
data Wait = Wait
    { waitSeconds :: Double
    , longestPause :: Int
    -- ^ In microseconds. The pauses between two attempts start with one millisecond and grow up to this one.
    }

{- | Repeat an action while its result says that another connection blocks it, and return the last result once the wait is over.
The time is measured instead of adding up the pauses, which last longer on a busy processor.
Cancellation interrupts the pauses even under 'mask'.
-}
whileBlocked :: Wait -> (a -> Bool) -> IO a -> IO a
whileBlocked wait blocked action = do
    start <- getMonotonicTime
    let go pause = do
            result <- action
            now <- getMonotonicTime
            if blocked result && now - start < waitSeconds wait
                then threadDelay pause >> go (min (longestPause wait) (2 * pause))
                else pure result
    go 1000

-- | Half a second, because somebody waits for the page, with long pauses, so that many waiting threads don’t keep the processor busy themselves.
requestWait :: Wait
requestWait = Wait{waitSeconds = 0.5, longestPause = 50000}
