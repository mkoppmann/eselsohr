{- |
Module      : Eselsohr.Store.SQLite.Backup
Description : Copying a stored collection for a backup or an export

'withCheckedCopy' copies a collection, which the application may use at the same time, and passes a connection to the copy to its callback:

1. It creates an empty file in the collections directory, opens it, and removes its name, so that nothing remains of the copy when the process ends for any reason.
2. It locks the stored collection for reading, checks its identity, version, and length, copies it, and closes it.
3. It checks the copy with 'checkCopy'.

'withBackup' also rebuilds this copy, checks the result, and passes the file to its callback, which therefore only gets a file that a restore accepts.
The rebuild leaves behind everything that belongs to no row.
It comes after a first check, because SQLite would run the definitions of a foreign schema and could repair some damage without a word.

Both callbacks can take their time, because nothing blocks the application anymore.
The temporary file needs as much space as the collection, and the rebuild as much memory.
-}
module Eselsohr.Store.SQLite.Backup
    ( BackupError (..)
    , withBackup
    , withCheckedCopy
    ) where

import Control.Exception (IOException, bracket, handle, mask_, try)
import Control.Monad (unless, void)
import Data.Bifunctor (first)
import Data.Int (Int64)
import Data.Text (Text)
import Database.SQLite.Simple (Connection (..), Only (..))
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3.Direct qualified as Direct
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.SQLite.Check (CopyError (..), checkCopy, inOrder)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, OpenError (..), Wait (..), collectionPath, directoryPath, whileBlocked, withExistingFile, withLockedCollection)
import System.Directory (removeFile)
import System.IO (Handle, SeekMode (..), hClose, hSeek, openBinaryTempFile)
import System.Posix.Files (fileSize, getSymbolicLinkStatus)

data BackupError
    = -- | The stored collection can’t be opened, or was blocked for the whole time.
      NotOpened OpenError
    | -- | The temporary copy can’t be created or written.
      NotCopied
    | -- | The copy isn’t a complete collection.
      Refused CopyError
    deriving stock (Eq, Show)

-- | Pass a handle at the start of a rebuilt copy to the callback, which must not keep it. The time is the one of 'withCheckedCopy'.
withBackup :: Double -> CollectionDirectory -> CollectionId -> (Handle -> IO a) -> IO (Either BackupError a)
withBackup seconds directory collection use = withEmptyFile directory $ \path file -> do
    made <- copyInto path file seconds directory collection $ \copy -> inOrder [rebuild copy, check file copy]
    case made of
        Left err -> pure (Left err)
        Right () -> hSeek file AbsoluteSeek 0 >> Right <$> use file

{- | Copy a collection and pass a connection to the copy to the callback, which must not keep it.
If another connection blocks the collection, repeat opening and copying it for about this many seconds, without a lock in between.
The pauses stay short, because additions that follow each other closely leave the collection free only for a few milliseconds.
-}
withCheckedCopy :: Double -> CollectionDirectory -> CollectionId -> (Connection -> IO (Either BackupError a)) -> IO (Either BackupError a)
withCheckedCopy seconds directory collection use = withEmptyFile directory $ \path file -> copyInto path file seconds directory collection use

-- | Create an empty file with a new name for the callback, and close it afterward.
withEmptyFile :: CollectionDirectory -> (FilePath -> Handle -> IO (Either BackupError a)) -> IO (Either BackupError a)
withEmptyFile directory use = bracket create (mapM_ (hClose . snd)) $ \case
    Left _ -> pure (Left NotCopied)
    Right (path, file) -> use path file
  where
    create = try @IOException (openBinaryTempFile (directoryPath directory) "backup.tmp")

-- | Copy a collection into the empty file with this path and handle, whose name it removes, and use the copy if it passes the check.
copyInto :: FilePath -> Handle -> Double -> CollectionDirectory -> CollectionId -> (Connection -> IO (Either BackupError a)) -> IO (Either BackupError a)
copyInto path file seconds directory collection use = do
    used <- withExistingFile path $ \copy -> do
        made <-
            inOrder
                [ first (const NotCopied) <$> removeName
                , avoidJournal copy
                , whileBlocked Wait{waitSeconds = seconds, longestPause = 1000} (== Left (NotOpened Busy)) (copyStored directory collection copy)
                , check file copy
                ]
        case made of
            Left err -> pure (Left err)
            Right () -> use copy
    case used of
        Left _ -> Left NotCopied <$ removeName
        Right result -> pure result
  where
    removeName = try @IOException (removeFile path)

-- | SQLite would look for a journal by the name that the file no longer has. Nobody needs an unfinished copy after a power loss.
avoidJournal :: Connection -> IO (Either BackupError ())
avoidJournal copy = databaseStep $ do
    journal <- SQL.query_ copy "PRAGMA main.journal_mode = OFF" :: IO [Only Text]
    SQL.execute_ copy "PRAGMA main.synchronous = OFF"
    pure (unless (journal == [Only "off"]) (Left NotCopied))

copyStored :: CollectionDirectory -> CollectionId -> Connection -> IO (Either BackupError ())
copyStored directory collection copy =
    either (Left . NotOpened) id
        <$> withLockedCollection directory collection (\stored -> inOrder [checkStored (collectionPath directory collection) stored, copyPages stored copy])

{- | Refuse a file that lacks its last bytes.
SQLite would read them as zeros, and the complete copy would hide the damage from 'checkCopy'.
A file with a write-ahead log can lack whole pages, which are in the log, and is refused as well.
A longer file isn’t damaged, because SQLite shortens a file only after a commit.
-}
checkStored :: FilePath -> Connection -> IO (Either BackupError ())
checkStored path stored = databaseStep $ do
    size <- try @IOException (fileSize <$> getSymbolicLinkStatus path)
    journal <- SQL.query_ stored "PRAGMA main.journal_mode" :: IO [Only Text]
    pages <- SQL.query_ stored "SELECT page_count * page_size FROM pragma_page_count, pragma_page_size" :: IO [Only Int64]
    pure $ case (size, pages) of
        _ | journal == [Only "wal"] -> Left (Refused UnsupportedJournal)
        (Right actual, [Only expected]) | toInteger actual >= toInteger expected -> Right ()
        _ -> Left (Refused WrongLength)

-- | Copy all pages in one step. Closing the connections fails as long as a backup isn’t finished.
copyPages :: Connection -> Connection -> IO (Either BackupError ())
copyPages stored copy = mask_ $ do
    started <- Direct.backupInit (connectionHandle copy) "main" (connectionHandle stored) "main"
    case started of
        Left _ -> pure (Left NotCopied)
        Right backup -> do
            copied <- Direct.backupStep backup (-1)
            finished <- Direct.backupFinish backup
            pure $ case (copied, finished) of
                (Right Direct.BackupDone, Right ()) -> Right ()
                _ -> Left NotCopied

check :: Handle -> Connection -> IO (Either BackupError ())
check file copy = first Refused . void <$> checkCopy file copy

rebuild :: Connection -> IO (Either BackupError ())
rebuild copy = databaseStep (Right () <$ SQL.execute_ copy "VACUUM")

databaseStep :: IO (Either BackupError ()) -> IO (Either BackupError ())
databaseStep = handle (\(_ :: SQL.SQLError) -> pure (Left NotCopied))
