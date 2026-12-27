{- |
Module      : Eselsohr.Store.SQLite.BackupDirectory
Description : Storing backups of all collections and deleting old ones

'backUpAll' stores a backup of each collection as a file of a directory, while the application may use the collections, and then deletes old backups of the same collection.
Nothing in the directory is changed except files with a name of 'backupFileName'.
An incomplete file has another extension, so a run that is killed leaves no file that looks like a backup.
A run deletes it once it is as old as an old backup, but not an empty file that 'withSeparateBackup' can leave.

The application may be compromised and have written anything to the collections directory, so SQLite opens none of its files, and nothing there decides about a path in the other one.
-}
module Eselsohr.Store.SQLite.BackupDirectory
    ( BackupProblem (..)
    , backUpAll
    , storeFile
    , backupFiles

      -- * Names
    , BackupFile (..)
    , Completeness (..)
    , backupFileName
    , parseBackupFileName

      -- * Old backups
    , outdated
    ) where

import Control.Exception (IOException, finally, onException, try)
import Control.Monad (guard, when)
import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as Lazy
import Data.List (partition, sortOn)
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, formatTime, nominalDay, parseTimeM)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Eselsohr.Id (CollectionId, parseCollectionId, renderCollectionId)
import Eselsohr.Store.SQLite.Backup (BackupError (..), withSeparateBackup)
import Eselsohr.Store.SQLite.Check (CopyError (..))
import Eselsohr.Store.SQLite.Internal.Files (createPrivate, exists, fileName, nameText, pathStatus, removeFiles, synchronize, synchronizeDirectory)
import Eselsohr.Store.SQLite.Internal.Steps (attempt)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, collectionPath, storedCollections)
import Eselsohr.Store.SQLite.Wait (Wait)
import Numeric.Natural (Natural)
import System.Directory.OsPath (canonicalizePath, listDirectory, renameFile)
import System.IO (Handle, hClose)
import System.OsPath (OsPath, takeDirectory, (</>))
import System.Posix.Files.PosixString (modificationTimeHiRes)

-- | Why a collection has no new backup, or still has all old ones.
data BackupProblem
    = -- | 'Eselsohr.Store.SQLite.Open.Missing' means that there are earlier backups of a collection without a file.
      NotBackedUp BackupError
    | -- | The new backup can’t be written completely.
      FileNotWritten
    | WrongBackupTime
    | -- | The deletion of the collection doesn’t lie between its last backup and now.
      WrongDeletionTime
    | -- | An old backup can’t be deleted, or the time at which the owner deleted the collection can’t be read.
      NotDeleted
    deriving stock (Eq, Show)

{- | Back up all collections into the directory at the path, and delete those of their backups that nobody needs to go back this number of days.
The result is 'Nothing' if one of the two directories can’t be read, and otherwise contains the collections with a problem, which doesn’t keep the others from being backed up.
It waits this long for each collection.
-}
backUpAll :: IO UTCTime -> Wait -> Natural -> CollectionDirectory -> OsPath -> IO (Maybe [(CollectionId, BackupProblem)])
backUpAll clock wait days directory target = do
    stored <- storedCollections directory
    listed <- try @IOException ((,) <$> canonicalizePath target <*> backupFiles target)
    case (stored, listed) of
        (Right collections, Right (temporary, files)) -> do
            let known = Set.toAscList . Set.fromList $ collections <> map backedUp files
            results <- traverse (\collection -> (collection,) <$> backUp temporary files collection) known
            pure (Just [(collection, problem) | (collection, Left problem) <- results])
        _ -> pure Nothing
  where
    -- The files were listed before the clock was read, so a run at the same time can’t add one that seems to be from the future.
    backUp temporary files collection = do
        start <- clock
        let new = BackupFile collection start Complete
            earlier = filter ((== collection) . backedUp) files
        written <- withSeparateBackup temporary wait directory collection (attempt FileNotWritten . storeFile (pathOf new) (pathOf new{completeness = Incomplete}))
        -- The owner can delete the collection while this waits for it, so the clock before that is no measure.
        later <- clock
        case written of
            Right (Right ()) -> deleteOutdated later Nothing (new : earlier)
            Right (Left problem) -> pure (Left problem)
            Left (Refused Deleted) -> do
                deletion <- attempt NotDeleted (lastChange (collectionPath directory collection))
                case deletion of
                    Left problem -> pure (Left problem)
                    Right time -> deleteOutdated later (Just time) earlier
            Left err -> pure (Left (NotBackedUp err))

    deleteOutdated now deletion backups = case outdated now days deletion backups of
        Left problem -> pure (Left problem)
        Right old -> attempt NotDeleted (removeFiles (map pathOf old))
    pathOf = (target </>) . backupFileName

-- | Also contains incomplete backups.
backupFiles :: OsPath -> IO [BackupFile]
backupFiles target = mapMaybe parseBackupFileName <$> listDirectory target

-- | Write the copy to the second path, where nothing may be yet, and rename the complete file to the first one. If this fails, neither path has a new file, unless only the directory can’t be synchronized.
storeFile :: OsPath -> OsPath -> Handle -> IO ()
storeFile path incomplete copy = do
    file <- createPrivate incomplete
    (`onException` removeFiles [incomplete]) $ do
        (Lazy.hGetContents copy >>= Lazy.hPut file) `finally` hClose file
        synchronize incomplete
        -- Another run would first have to create the incomplete file, so no run takes this name before the renaming.
        occupied <- exists path
        when occupied (ioError (userError "There is already a backup with this name."))
        renameFile incomplete path
        synchronizeDirectory (takeDirectory path)

-- | Nothing writes to the file of a deleted collection, so this is the time of its deletion, unless the operator corrected it.
lastChange :: OsPath -> IO UTCTime
lastChange path = posixSecondsToUTCTime . modificationTimeHiRes <$> pathStatus path

------------------------------------------------------------------------
-- Names
------------------------------------------------------------------------

data BackupFile = BackupFile
    { backedUp :: CollectionId
    , begun :: UTCTime
    -- ^ The name leaves out fractions of a second.
    , completeness :: Completeness
    }
    deriving stock (Eq, Show)

data Completeness = Complete | Incomplete
    deriving stock (Eq, Show)

-- | The name has no colons, because some file systems forbid them.
backupFileName :: BackupFile -> OsPath
backupFileName (BackupFile collection time complete) = fileName (Text.intercalate "." [renderCollectionId collection, Text.pack (formatTime defaultTimeLocale timeFormat time), extension])
  where
    extension = case complete of
        Complete -> "sqlite"
        Incomplete -> "tmp"

parseBackupFileName :: OsPath -> Maybe BackupFile
parseBackupFileName name = case Text.splitOn "." <$> nameText name of
    Just [identifier, time, extension] -> do
        file <-
            BackupFile
                <$> either (const Nothing) Just (parseCollectionId identifier)
                <*> parseTimeM False defaultTimeLocale timeFormat (Text.unpack time)
                <*> lookup extension [("sqlite", Complete), ("tmp", Incomplete)]
        file <$ guard (backupFileName file == name)
    _ -> Nothing

timeFormat :: String
timeFormat = "%Y-%m-%dT%H-%M-%SZ"

------------------------------------------------------------------------
-- Old backups
------------------------------------------------------------------------

{- | Choose the files of one collection to delete at this time, so that its state on each of the last days, whose number is given, remains available.
The other time is the one at which the owner deleted the collection, if this happened.

* A complete backup is chosen once the next one, or the deletion after the last one, is older than this number of days. The newest one of a collection that still exists therefore stays, however old it is.
* At most the two oldest ones are chosen, because all of them look old if the clock is ahead. One wouldn’t be enough to catch up with a lower number of days.
* An incomplete file is chosen once it is older than this number of days.
* If a file or the deletion is from the future, or the deletion older than the last backup, the clock is or was wrong, and none is chosen.
-}
outdated :: UTCTime -> Natural -> Maybe UTCTime -> [BackupFile] -> Either BackupProblem [BackupFile]
outdated now days deletion files
    | any ((> now) . begun) files = Left WrongBackupTime
    | any (\time -> time > now || any ((> time) . begun) complete) deletion = Left WrongDeletionTime
    | otherwise = Right (filter (old . begun) incomplete <> take 2 [file | (file, next) <- zip complete successors, old (begun file), any old next])
  where
    (complete, incomplete) = first (sortOn begun) (partition ((== Complete) . completeness) files)
    successors = drop 1 (map (Just . begun) complete) <> [deletion]
    old time = time < addUTCTime (negate (fromIntegral days * nominalDay)) now
