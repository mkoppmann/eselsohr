{- |
Module      : Eselsohr.Store.SQLite.Backup
Description : Copying a stored collection for a backup or an export

The functions with a callback copy a collection, which the application may use at the same time, into a file that loses its name before it is filled, so that nothing remains of the copy when the process ends for any reason.
The callbacks can take their time, because nothing blocks the application anymore.

'withBackup' and 'withSeparateBackup' also rebuild the copy, which leaves behind everything that belongs to no row, and check it again, so their callbacks only get a file that a restore accepts.
The first check comes before the rebuild, because SQLite would run the definitions of a foreign schema and could repair some damage without a word.
The temporary file needs as much space as the collection, and the rebuild as much memory.
-}
module Eselsohr.Store.SQLite.Backup
    ( BackupError (..)
    , withBackup
    , withSeparateBackup
    , lockShared
    , withCheckedCopy
    , emptyCopies
    ) where

import Control.Exception (bracket, finally, handle, mask_, try)
import Control.Monad (filterM, unless)
import Data.Bifunctor (first)
import Data.ByteString qualified as ByteString
import Data.Char (isAlphaNum, isAscii)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple (Connection (..), Only (..))
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3.Direct qualified as Direct
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.SQLite.Check (CopyError (..), checkCopyOf, inOrder)
import Eselsohr.Store.SQLite.Internal.Files (createTemporary, fileName, nameText, openRegular, pathStatus)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, OpenError (..), Wait (..), collectionPath, directoryPath, whileBlocked, withExistingFile, withLockedCollection)
import Foreign.C.Error (Errno (..), eACCES, eAGAIN)
import GHC.IO.Exception (IOException (..))
import System.Directory.OsPath (listDirectory, removeFile)
import System.IO (Handle, SeekMode (..), hClose, hFlush, hSeek)
import System.IO.Error (isDoesNotExistError)
import System.OsPath (OsPath, (</>))
import System.Posix.Files.PosixString (fileSize, isRegularFile)
import System.Posix.IO.PosixString (LockRequest (..), OpenMode (..), defaultFileFlags, setLock)
import System.Posix.Types (Fd)

data BackupError
    = -- | The stored collection can’t be opened, or was blocked for the whole time.
      NotOpened OpenError
    | -- | A write was interrupted, and nothing has opened the collection since then, so that SQLite would undo it.
      Interrupted
    | -- | The temporary copy can’t be created or written.
      NotCopied
    | -- | The copy isn’t a complete collection.
      Refused CopyError
    deriving stock (Eq, Show)

-- | Pass a handle at the start of the copy to the callback, which must not keep it. The time is the one of 'withCheckedCopy'.
withBackup :: Double -> CollectionDirectory -> CollectionId -> (Handle -> IO a) -> IO (Either BackupError a)
withBackup seconds directory collection =
    rebuiltCopy (directoryPath directory) collection $ \_ -> copyStored seconds directory collection

{- | Make the copy in another directory, whose absolute path contains no links.

Somebody who can write to the collections directory could place files there that make SQLite change others, such as a journal that names a file, which SQLite then deletes.
So SQLite only opens the copy.
No other connection of this process may use the collection, because closing a file releases all locks that the process holds on it.
-}
withSeparateBackup :: OsPath -> Double -> CollectionDirectory -> CollectionId -> (Handle -> IO a) -> IO (Either BackupError a)
withSeparateBackup temporary seconds directory collection =
    rebuiltCopy temporary collection $ \file _ -> copyBytes seconds (collectionPath directory collection) file

-- | Pass on a file that the action filled, after a check, a rebuild, and another check.
rebuiltCopy :: OsPath -> CollectionId -> (Handle -> Connection -> IO (Either BackupError ())) -> (Handle -> IO a) -> IO (Either BackupError a)
rebuiltCopy temporary collection fill use = withEmptyFile temporary $ \path file -> do
    made <- copyInto path file collection (fill file) $ \copy -> inOrder [rebuild copy, check file collection copy]
    case made of
        Left err -> pure (Left err)
        Right () -> hSeek file AbsoluteSeek 0 >> Right <$> use file

{- | Pass a connection to the copy to the callback, which must not keep it.
If another connection blocks the collection, repeat opening and copying it for about this many seconds, without a lock in between.
The pauses stay short, because additions that follow each other closely leave the collection free only for a few milliseconds.
-}
withCheckedCopy :: Double -> CollectionDirectory -> CollectionId -> (Connection -> IO (Either BackupError a)) -> IO (Either BackupError a)
withCheckedCopy seconds directory collection use = withEmptyFile (directoryPath directory) $ \path file -> copyInto path file collection (copyStored seconds directory collection) use

withEmptyFile :: OsPath -> (OsPath -> Handle -> IO (Either BackupError a)) -> IO (Either BackupError a)
withEmptyFile directory use = bracket create (mapM_ (hClose . snd)) $ \case
    Left _ -> pure (Left NotCopied)
    Right (path, file) -> use path file
  where
    create = try @IOException (createTemporary (directory </> fileName "backup") (fileName ".tmp"))

-- | The files that 'withEmptyFile' created and a killed backup left behind before it removed the name.
emptyCopies :: OsPath -> IO [OsPath]
emptyCopies directory = listDirectory directory >>= filterM isEmpty . map (directory </>) . filter named
  where
    named name = any isRandom (nameText name >>= Text.stripPrefix "backup" >>= Text.stripSuffix ".tmp")
    isRandom part = Text.length part == 6 && Text.all (\c -> isAscii c && isAlphaNum c) part
    isEmpty path = (\status -> isRegularFile status && fileSize status == 0) <$> pathStatus path

-- | Remove the name of the empty file, let the action fill it, and use the copy if it is the one of this collection and passes the check.
copyInto :: OsPath -> Handle -> CollectionId -> (Connection -> IO (Either BackupError ())) -> (Connection -> IO (Either BackupError a)) -> IO (Either BackupError a)
copyInto path file collection fill use = do
    used <- withExistingFile path $ \copy -> do
        made <-
            inOrder
                [ first (const NotCopied) <$> removeName
                , fill copy
                , check file collection copy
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

copyStored :: Double -> CollectionDirectory -> CollectionId -> Connection -> IO (Either BackupError ())
copyStored seconds directory collection copy = inOrder [avoidJournal copy, patiently seconds copyLocked]
  where
    copyLocked =
        either (Left . NotOpened) id
            <$> withLockedCollection directory collection (\stored -> inOrder [checkStored (collectionPath directory collection) stored, copyPages stored copy])

patiently :: Double -> IO (Either BackupError ()) -> IO (Either BackupError ())
patiently seconds = whileBlocked Wait{waitSeconds = seconds, longestPause = 1000} (== Left (NotOpened Busy))

{- | Refuse a file that lacks its last bytes, which SQLite would read as zeros, so that the complete copy would hide the damage.
A file with a write-ahead log can lack whole pages, which are in the log, and is refused as well.
A longer file isn’t damaged, because SQLite shortens a file only after a commit.
-}
checkStored :: OsPath -> Connection -> IO (Either BackupError ())
checkStored path stored = databaseStep $ do
    size <- try @IOException (fileSize <$> pathStatus path)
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

{- | Copy the file without SQLite, but under the same lock as one of its readers, so that no connection can write to the file meanwhile.
A journal that starts with something else than a zero then belongs to an interrupted write, because SQLite only begins it like this under its exclusive lock.
-}
copyBytes :: Double -> OsPath -> Handle -> IO (Either BackupError ())
copyBytes seconds path copy = bracket (try @IOException (openStored path)) (mapM_ (hClose . snd)) $ \case
    Left err -> pure (Left (NotOpened (if isDoesNotExistError err then Missing else Unavailable)))
    Right (descriptor, stored) -> patiently seconds (inOrder [lockShared descriptor, checkJournal, copied stored])
  where
    openStored file = openRegular file ReadOnly defaultFileFlags
    checkJournal = do
        begun <- try @IOException (bracket (snd <$> openStored (path <> fileName "-journal")) hClose (`ByteString.hGet` 1))
        pure $ case begun of
            Left err -> unless (isDoesNotExistError err) (Left (NotOpened Unavailable))
            Right start -> unless (ByteString.all (== 0) start) (Left Interrupted)
    copied stored = first (const NotCopied) <$> try @IOException (copyRest stored copy)

{- | Lock a file for reading like SQLite, until it is closed.
The first of the two locks only lasts a moment.
A connection that waits for readers before it writes prevents this lock, so that new readers don’t keep it waiting.
A lock of the whole file would do harm, because SQLite takes a lock of the byte between the two for a write in progress, and then reads an interrupted one as if it were complete.
See <https://www.sqlite.org/lockingv3.html>, and @PENDING_BYTE@ in the source of SQLite.
-}
lockShared :: Fd -> IO (Either BackupError ())
lockShared stored = first classify <$> try ((set ReadLock pending >> set ReadLock shared) `finally` set Unlock pending)
  where
    pending = (0x40000000, 1)
    shared = (0x40000002, 510)
    set request (start, size) = setLock stored (request, AbsoluteSeek, start, size)
    classify err = NotOpened (if fmap Errno (ioe_errno err) `elem` [Just eAGAIN, Just eACCES] then Busy else Unavailable)

copyRest :: Handle -> Handle -> IO ()
copyRest from to = do
    part <- ByteString.hGetSome from 65536
    if ByteString.null part then hFlush to else ByteString.hPut to part >> copyRest from to

check :: Handle -> CollectionId -> Connection -> IO (Either BackupError ())
check file collection copy = first Refused <$> checkCopyOf collection file copy

rebuild :: Connection -> IO (Either BackupError ())
rebuild copy = inOrder [avoidJournal copy, databaseStep (Right () <$ SQL.execute_ copy "VACUUM")]

databaseStep :: IO (Either BackupError ()) -> IO (Either BackupError ())
databaseStep = handle (\(_ :: SQL.SQLError) -> pure (Left NotCopied))
