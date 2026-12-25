{- |
Module      : Eselsohr.Store.SQLite.Cleanup
Description : Removing the files of deleted collections

The application only empties a deleted collection, because another request could still use its file.
'cleanUp' removes such files, for which it takes the t'ExclusiveLock', and everything that interrupted backups and restores left in the collections directory.

It opens each collection alone, so that SQLite first undoes an interrupted deletion, and checks it with 'checkCopyOf'.
Only 'Deleted' leads to a removal, so a damaged file stays, even if no article can be found in it.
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
import Data.Bifunctor (bimap)
import Data.List (sort)
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.SQLite.Backup (emptyCopies)
import Eselsohr.Store.SQLite.BackupDirectory (BackupFile (..), backupFiles)
import Eselsohr.Store.SQLite.Check (CopyError (..), checkCopyOf)
import Eselsohr.Store.SQLite.Internal.Files (journals, openRegular, removeFiles, withJournals)
import Eselsohr.Store.SQLite.Lock (ExclusiveLock, lockedDirectory)
import Eselsohr.Store.SQLite.Open (OpenError (..), collectionPath, directoryPath, recoverCollection, storedCollections)
import Eselsohr.Store.SQLite.Restore (copyPath)
import System.IO (hClose)
import System.Posix.IO (OpenMode (..), defaultFileFlags)

-- | What happened to the file of a collection that its owner deleted.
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

{- | Clean up, and return what happened to each collection, except for those that can still be used.
Collections with a backup in the directory at the path keep their files.
-}
cleanUp :: ExclusiveLock -> Maybe FilePath -> IO (Either CleanupError [(CollectionId, Either CleanupProblem Cleaned)])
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
                    pure (Right (mapMaybe (traverse sequenceA) results))
                _ -> pure (Left NoCollections)

-- | Remove what a restore and a backup leave behind when they are killed. Because of the lock, none of them is running.
removeLeftovers :: ExclusiveLock -> IO ()
removeLeftovers lock = do
    empty <- emptyCopies (directoryPath (lockedDirectory lock))
    removeFiles (withJournals (copyPath lock) <> empty)

-- | Remove the file of a collection if its owner deleted it and the set doesn’t contain it. A collection that can still be used gives 'Nothing'.
cleanUpCollection :: ExclusiveLock -> Set CollectionId -> CollectionId -> IO (Either CleanupProblem (Maybe Cleaned))
cleanUpCollection lock known collection = either (Left . NotOpened) id <$> recoverCollection directory collection checkRecovered
  where
    directory = lockedDirectory lock
    path = collectionPath directory collection

    -- Closing this file also releases the locks of SQLite, so it stays open until the end.
    checkRecovered connection = bracket (try @IOException (openRegular path ReadOnly defaultFileFlags)) (mapM_ (hClose . snd)) $ \case
        Left _ -> pure (Left (NotOpened Unavailable))
        Right (_, file) -> checkCopyOf collection file connection >>= settle

    settle = \case
        Right () -> pure (Right Nothing)
        Left Deleted | collection `Set.member` known -> pure (Right (Just Kept))
        Left Deleted -> bimap (const NotRemoved) (const (Just Removed)) <$> try @IOException (removeFiles (journals path <> [path]))
        Left err -> pure (Left (Refused err))
