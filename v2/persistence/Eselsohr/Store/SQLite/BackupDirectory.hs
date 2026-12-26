{- |
Module      : Eselsohr.Store.SQLite.BackupDirectory
Description : Storing backups of all collections and deleting old ones

'backUpAll' stores a backup of each collection as a file of a directory, while the application may use the collections, and then deletes old backups of the same collection.
A problem with one collection doesn’t keep it from continuing with the next one.

The name of a file, given by 'backupFileName', says to which collection it belongs and when the backup began, and nothing else in the directory is ever changed.
An incomplete file has another name, so a run that is killed leaves no file that looks like a backup. A later one deletes the incomplete file, but not an empty one that 'withSeparateBackup' can leave.

'outdated' decides which files are deleted, and keeps some that are old enough, because the clock can be wrong and the deletion of a collection a mistake.
Nothing is deleted without a new backup, unless the owner deleted the collection.

The application may be compromised and have written anything to the collections directory, so nothing there decides about a path in the other one, and SQLite opens none of its files.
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
import Data.List qualified as List
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, formatTime, nominalDay, parseTimeM)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Eselsohr.Id (CollectionId, parseCollectionId, renderCollectionId)
import Eselsohr.Store.SQLite.Backup (BackupError (..), withSeparateBackup)
import Eselsohr.Store.SQLite.Check (CopyError (..))
import Eselsohr.Store.SQLite.Internal.Files (createPrivate, exists, removeFiles, synchronize, synchronizeDirectory)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, collectionPath, storedCollections)
import Numeric.Natural (Natural)
import System.Directory (canonicalizePath, listDirectory, renameFile)
import System.FilePath (takeDirectory, (</>))
import System.IO (Handle, hClose)
import System.Posix.Files (getSymbolicLinkStatus, modificationTimeHiRes)

-- | Why a collection has no new backup, or still has all old ones.
data BackupProblem
    = -- | There is no backup to store. 'Eselsohr.Store.SQLite.Open.Missing' means that the directory contains earlier ones of a collection without a file.
      NotBackedUp BackupError
    | -- | The new backup can’t be written completely.
      FileNotWritten
    | -- | A backup is from the future.
      WrongBackupTime
    | -- | The deletion of the collection doesn’t lie between its last backup and now.
      WrongDeletionTime
    | -- | An old backup can’t be deleted, or the time at which the owner deleted the collection can’t be read.
      NotDeleted
    deriving stock (Eq, Show)

{- | Back up all collections into the directory at the path, and delete those of their backups that nobody needs to go back this number of days.
The result is 'Nothing' if one of the two directories can’t be read, and otherwise contains the collections with a problem.
The seconds are those of 'withSeparateBackup' for each collection.
-}
backUpAll :: IO UTCTime -> Double -> Natural -> CollectionDirectory -> FilePath -> IO (Maybe [(CollectionId, BackupProblem)])
backUpAll clock seconds days directory target = do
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
        now <- clock
        let new = BackupFile collection now Complete
            earlier = filter ((== collection) . backedUp) files
        stored <- withSeparateBackup temporary seconds directory collection (attempt FileNotWritten . storeFile (pathOf new) (pathOf new{completeness = Incomplete}))
        -- The owner can delete the collection while this waits for it, so the clock before that is no measure.
        later <- clock
        case stored of
            Right (Right ()) -> deleteOutdated (outdated later days Nothing (new : earlier))
            Right (Left problem) -> pure (Left problem)
            Left (Refused Deleted) -> do
                deletion <- attempt NotDeleted (lastChange (collectionPath directory collection))
                case deletion of
                    Left problem -> pure (Left problem)
                    Right time -> deleteOutdated (outdated later days (Just time) earlier)
            Left err -> pure (Left (NotBackedUp err))

    deleteOutdated = either (pure . Left) (attempt NotDeleted . removeFiles . map pathOf)
    pathOf = (target </>) . backupFileName

-- | The backups in the directory at the path, also incomplete ones.
backupFiles :: FilePath -> IO [BackupFile]
backupFiles target = mapMaybe parseBackupFileName <$> listDirectory target

-- | Write the copy to the second path, where nothing may be yet, and rename the complete file to the first one. If this fails, neither path has a new file, unless only the directory can’t be synchronized.
storeFile :: FilePath -> FilePath -> Handle -> IO ()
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
lastChange :: FilePath -> IO UTCTime
lastChange path = posixSecondsToUTCTime . modificationTimeHiRes <$> getSymbolicLinkStatus path

attempt :: BackupProblem -> IO a -> IO (Either BackupProblem a)
attempt problem action = first (const problem) <$> try @IOException action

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
backupFileName :: BackupFile -> FilePath
backupFileName (BackupFile collection time complete) = List.intercalate "." [Text.unpack (renderCollectionId collection), formatTime defaultTimeLocale timeFormat time, extension]
  where
    extension = case complete of
        Complete -> "sqlite"
        Incomplete -> "tmp"

-- | Accept only names that 'backupFileName' gives.
parseBackupFileName :: FilePath -> Maybe BackupFile
parseBackupFileName name = case Text.splitOn "." (Text.pack name) of
    [identifier, time, extension] -> do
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
* At most two of them are chosen, the oldest ones, because all of them look old if the clock is ahead. One wouldn’t be enough to catch up with a lower number of days.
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
