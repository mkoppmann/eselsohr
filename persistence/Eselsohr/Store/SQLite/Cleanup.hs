{- |
Module      : Eselsohr.Store.SQLite.Cleanup
Description : Removing the files of deleted collections

The application only empties a deleted collection, because another request could still use its file.
'cleanUp' removes such files, and everything that interrupted backups and restores left in the collections directory.

It opens each collection alone, so that SQLite first undoes an interrupted deletion.
Only the result 'Deleted' of 'checkCopyOf' leads to a removal, so a damaged file stays, even if no article can be found in it.
If the caller names the directory of the backups, a file also stays as long as this contains one of the collection, because 'Eselsohr.Store.SQLite.BackupDirectory.backUpAll' takes the time of the deletion from the file, and reports backups without one.

If the process ends in between, each file is either removed or complete.
-}
module Eselsohr.Store.SQLite.Cleanup
    ( Cleaned (..)
    , CleanupProblem (..)
    , CleanupError (..)
    , cleanUp
    ) where

import Control.Exception (IOException, bracket, try)
import Data.List (sort)
import Data.Set (Set)
import Data.Set qualified as Set
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.SQLite.Backup (leftoverCopies)
import Eselsohr.Store.SQLite.BackupDirectory (BackupFile (..), backupFiles)
import Eselsohr.Store.SQLite.Check (CopyError (..), checkCopyOf)
import Eselsohr.Store.SQLite.Internal.Files (journals, openRegular, removeFiles, withJournals)
import Eselsohr.Store.SQLite.Internal.Steps (attempt)
import Eselsohr.Store.SQLite.Lock (ExclusiveLock, lockedDirectory)
import Eselsohr.Store.SQLite.Open (OpenError (..), collectionPath, directoryPath, recoverCollection, storedCollections)
import Eselsohr.Store.SQLite.Restore (unfinishedPath)
import System.IO (hClose)
import System.OsPath (OsPath)
import System.Posix.IO.PosixString (OpenMode (..), defaultFileFlags)

data Cleaned
    = Removed
    | -- | There are still backups of the collection.
      Kept
    deriving stock (Eq, Show)

data CleanupProblem
    = -- | The collection can’t be opened, recovered, or written, or another program uses it.
      NotOpened OpenError
    | -- | The file isn’t an intact collection with the identity in its name.
      Refused CopyError
    | -- | The owner deleted the collection, but its file can’t be removed.
      NotRemoved
    deriving stock (Eq, Show)

-- | Why nothing was done to any collection.
data CleanupError
    = -- | The directory with the backups can’t be read.
      NoBackups
    | -- | The directory with the collections can’t be read, or what an interrupted backup or restore left there can’t be removed.
      NoCollections
    deriving stock (Eq, Show)

-- | Remove the files of deleted collections, except those with a backup in the directory at the path, and return what happened to each collection that can’t be used anymore.
cleanUp :: ExclusiveLock -> Maybe OsPath -> IO (Either CleanupError [(CollectionId, Either CleanupProblem Cleaned)])
cleanUp lock target =
    try @IOException (maybe (pure []) backupFiles target) >>= \case
        Left _ -> pure (Left NoBackups)
        Right files -> do
            cleared <- try @IOException (removeLeftovers lock)
            stored <- storedCollections (lockedDirectory lock)
            case (cleared, stored) of
                (Right (), Right collections) -> do
                    let known = Set.fromList (map backedUp files)
                    results <- traverse (\collection -> (collection,) <$> cleanUpCollection lock known collection) (sort collections)
                    pure (Right [(collection, outcome) | (collection, Just outcome) <- results])
                _ -> pure (Left NoCollections)

-- | Because of the lock, no restore or backup is running.
removeLeftovers :: ExclusiveLock -> IO ()
removeLeftovers lock = do
    copies <- leftoverCopies (directoryPath (lockedDirectory lock))
    removeFiles (withJournals (unfinishedPath lock) <> copies)

-- | A collection that can still be used gives 'Nothing', and one in the set keeps its file.
cleanUpCollection :: ExclusiveLock -> Set CollectionId -> CollectionId -> IO (Maybe (Either CleanupProblem Cleaned))
cleanUpCollection lock known collection = either (Just . Left . NotOpened) id <$> recoverCollection directory collection checkRecovered
  where
    directory = lockedDirectory lock
    path = collectionPath directory collection

    -- Closing this file also releases the locks of SQLite, so it stays open until the end.
    checkRecovered connection = bracket (try @IOException (openRegular path ReadOnly defaultFileFlags)) (mapM_ (hClose . snd)) $ \case
        Left _ -> pure (Just (Left (NotOpened Unavailable)))
        Right (_, file) -> checkCopyOf collection file connection >>= settle

    settle = \case
        Right () -> pure Nothing
        Left Deleted
            | collection `Set.member` known -> pure (Just (Right Kept))
            | otherwise -> Just <$> attempt NotRemoved (Removed <$ removeFiles (journals path <> [path]))
        Left err -> pure (Just (Left (Refused err)))
