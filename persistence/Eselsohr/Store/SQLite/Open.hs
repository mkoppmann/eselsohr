{- |
Module      : Eselsohr.Store.SQLite.Open
Description : Opening existing collection databases

The functions that open a collection never create one.
A missing collection file is 'Missing', while links, other file types, and other failures of the file system are 'Unavailable'.
The callbacks of all functions must not keep the connection, which ends with them.
Connections have no busy timeout, because "Eselsohr.Store.SQLite.Wait" waits in Haskell instead.
-}
module Eselsohr.Store.SQLite.Open
    ( -- * Library
      isLibrarySupported

      -- * Collection opening
    , CollectionDirectory
    , OpenError (..)
    , mkCollectionDirectory
    , directoryPath
    , collectionPath
    , storedCollections
    , withExistingCollection
    , withPatience
    , recoverCollection
    , Connection
    , checkCollection
    , storedIdentity

      -- * Connection setup
    , withExistingFile
    ) where

import Control.Exception (IOException, catch, finally, mask, throwIO, try)
import Control.Monad (join, unless)
import Data.Bifunctor (first)
import Data.Maybe (mapMaybe)
import Data.Text qualified as Text
import Eselsohr.Id (CollectionId, parseCollectionId, renderCollectionId)
import Eselsohr.SQLite (Connection, Value (..), isLibrarySupported)
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store.SQLite.Codec (catchConversionErrors, fromCollectionBytes)
import Eselsohr.Store.SQLite.Internal.Files (fileName, nameText, pathBytes, pathStatus)
import Eselsohr.Store.SQLite.Internal.Steps (inOrder)
import Eselsohr.Store.SQLite.Schema (hasKnownVersion)
import Eselsohr.Store.SQLite.Wait (Wait, requestWait, whileBlocked)
import System.Directory.OsPath (canonicalizePath, listDirectory, makeAbsolute)
import System.IO.Error (isDoesNotExistError)
import System.OsPath (OsPath, isAbsolute, isValid, (</>))
import System.OsString.Internal.Types (getOsString)
import System.Posix.Files.PosixString (fileAccess, isDirectory, isRegularFile)

------------------------------------------------------------------------
-- Collection opening
------------------------------------------------------------------------

newtype CollectionDirectory = CollectionDirectory OsPath

data OpenError = Missing | Unavailable | InvalidMetadata | UnsupportedSchema | Busy | DatabaseFault
    deriving stock (Eq, Show)

mkCollectionDirectory :: OsPath -> IO (Either OpenError CollectionDirectory)
mkCollectionDirectory input
    | not (isValid input) = pure (Left Unavailable)
    | otherwise = filesystemCheck $ do
        root <- makeAbsolute input >>= canonicalizePath
        status <- pathStatus root
        pure $ if isDirectory status then Right (CollectionDirectory root) else Left Unavailable

-- | An absolute path without links.
directoryPath :: CollectionDirectory -> OsPath
directoryPath (CollectionDirectory root) = root

collectionPath :: CollectionDirectory -> CollectionId -> OsPath
collectionPath directory collection = directoryPath directory </> fileName (renderCollectionId collection <> ".sqlite")

-- | The collections whose names are those of files in the directory. Nothing looks at these files, so they can be damaged or something else.
storedCollections :: CollectionDirectory -> IO (Either OpenError [CollectionId])
storedCollections directory = filesystemCheck (Right . mapMaybe collectionOf <$> listDirectory (directoryPath directory))
  where
    collectionOf name = nameText name >>= Text.stripSuffix ".sqlite" >>= parseCollectionId

withExistingCollection :: CollectionDirectory -> CollectionId -> (Connection -> IO a) -> IO (Either OpenError a)
withExistingCollection = withPatience requestWait

-- | Open a collection, and wait this long for a connection that keeps it from being read.
withPatience :: Wait -> CollectionDirectory -> CollectionId -> (Connection -> IO a) -> IO (Either OpenError a)
withPatience wait directory collection = withCheckedFile (collectionPath directory collection) $ \connection ->
    whileBlocked wait (== Left Busy) (checkCollection connection collection)

{- | Let SQLite undo an interrupted transaction and look at the result, for a caller that replaces or removes the file afterward.
Another connection that reads or writes makes this fail with 'Busy', without a wait.
A write-ahead log is moved into the file, and its other connections are noticed even while they are idle.
Neither the identity nor the version is checked, and SQLite reports some damage as 'InvalidMetadata', but not all.
A file that the process can’t write is 'Unavailable', because SQLite would open it only for reading and not lock it alone.
-}
recoverCollection :: CollectionDirectory -> CollectionId -> (Connection -> IO a) -> IO (Either OpenError a)
recoverCollection directory collection = withCheckedFile path lockWritable
  where
    path = collectionPath directory collection
    lockWritable connection = do
        writable <- try @IOException (fileAccess (getOsString path) False True False)
        if writable == Right True then lockAlone connection else pure (Left Unavailable)
    -- With the usual locking mode, SQLite would ignore the readers of a write-ahead log.
    lockAlone connection = databaseCheck $ do
        _ <- SQL.query_ connection "PRAGMA main.locking_mode = EXCLUSIVE" :: IO [[Value]]
        SQL.execute_ connection "BEGIN EXCLUSIVE"
        SQL.execute_ connection "ROLLBACK"
        -- Closing the connection would do this too, but without reporting a failure.
        _ <- SQL.query_ connection "PRAGMA main.wal_checkpoint(TRUNCATE)" :: IO [[Value]]
        pure ()

withCheckedFile :: OsPath -> (Connection -> IO (Either OpenError ())) -> (Connection -> IO a) -> IO (Either OpenError a)
withCheckedFile path check use = do
    regular <- checkCollectionFile path
    case regular of
        Left err -> pure (Left err)
        Right () -> fmap join . withExistingFile path $ \connection -> do
            checked <- check connection
            case checked of
                Left err -> pure (Left err)
                Right () -> Right <$> use connection

checkCollectionFile :: OsPath -> IO (Either OpenError ())
checkCollectionFile path = check `catch` (pure . Left . classify)
  where
    check = do
        status <- pathStatus path
        pure $ if isRegularFile status then Right () else Left Unavailable
    classify exception = if isDoesNotExistError exception then Missing else Unavailable

checkCollection :: Connection -> CollectionId -> IO (Either OpenError ())
checkCollection connection collection = inOrder [checkIdentity connection collection, checkVersion connection]

------------------------------------------------------------------------
-- Connection setup
------------------------------------------------------------------------

{- | Open the file at a literal absolute path, without a check of what it contains.
SQLite may fall back to a read-only connection when it can’t open the file for writing.
-}
withExistingFile :: OsPath -> (Connection -> IO a) -> IO (Either OpenError a)
withExistingFile path use
    | not (isAbsolute path && isValid path) = pure (Left Unavailable)
    | otherwise = mask $ \restore -> do
        acquired <- databaseCheck (SQL.openFile (pathBytes path))
        case acquired of
            Left err -> pure (Left err)
            Right connection -> restore (useConfiguredConnection connection use) `finally` SQL.close connection

useConfiguredConnection :: Connection -> (Connection -> IO a) -> IO (Either OpenError a)
useConfiguredConnection connection use = do
    configured <- configure connection
    case configured of
        Left err -> pure (Left err)
        Right () -> Right <$> use connection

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

validateSettings :: [[Value]] -> [[Value]] -> [[Value]] -> [[Value]] -> Either OpenError ()
validateSettings [[Integer 1]] [[Integer 0]] [[Integer 0]] [[Integer 2]] = Right ()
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

readIdentity :: Connection -> IO [[Value]]
readIdentity connection = do
    -- A virtual table would run the code of an extension, such as full-text search, and only the text of its definition reveals it for certain.
    objects <- SQL.query_ connection "SELECT type, (SELECT count(*) FROM sqlite_schema WHERE instr(lower(CAST(sql AS TEXT)), 'virtual') > 0) FROM sqlite_schema WHERE name = 'collection_meta'"
    if objects /= [[Text "table", Integer 0]]
        then pure []
        else
            SQL.query_ connection "SELECT singleton, collection_id FROM collection_meta LIMIT 2" `catch` \exception ->
                if SQL.errorKind exception == SQL.Rejected then pure [] else throwIO exception

decodeIdentity :: [[Value]] -> Either OpenError CollectionId
decodeIdentity [[Integer 1, Blob bytes]] = first (const InvalidMetadata) (fromCollectionBytes bytes)
decodeIdentity _ = Left InvalidMetadata

checkVersion :: Connection -> IO (Either OpenError ())
checkVersion connection = do
    known <- databaseCheck (hasKnownVersion connection)
    pure (known >>= \supported -> unless supported (Left UnsupportedSchema))

filesystemCheck :: IO (Either OpenError a) -> IO (Either OpenError a)
filesystemCheck action = action `catch` \(_ :: IOException) -> pure (Left Unavailable)

databaseCheck :: IO a -> IO (Either OpenError a)
databaseCheck action = (Right <$> action) `catch` (pure . Left . databaseError . SQL.errorKind)

databaseError :: SQL.ErrorKind -> OpenError
databaseError = \case
    SQL.Blocked -> Busy
    SQL.Unopenable -> Unavailable
    SQL.Damaged -> InvalidMetadata
    SQL.Rejected -> DatabaseFault
    SQL.Failed _ -> DatabaseFault
