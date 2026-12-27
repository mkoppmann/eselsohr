{- |
Module      : Eselsohr.Store.SQLite.Backup
Description : Copying a stored collection for a backup or an export

The functions with a callback copy a collection, which the application may use at the same time, into a file that loses its name before it is filled, so that nothing remains of the copy when the process ends for any reason.
The callbacks can take their time, because nothing blocks the application anymore.
No other connection of this process may use the collection, because closing a file releases all locks that the process holds on it.

SQLite never opens the stored collection for 'withSeparateBackup'.
'withBackup' and 'withCheckedCopy' let it do this before they copy, so that it undoes an interrupted write.

The backups are also rebuilt, which leaves behind everything that belongs to no row, and checked again, so their callbacks only get a file that a restore accepts.
The first check comes before the rebuild, because SQLite would run the definitions of a foreign schema and could repair some damage without a word.
The temporary file needs as much space as the collection, and the rebuild as much memory.
-}
module Eselsohr.Store.SQLite.Backup
    ( BackupError (..)
    , withBackup
    , withSeparateBackup
    , lockShared
    , withCheckedCopy
    , leftoverCopies
    ) where

import Control.Exception (bracket, finally, handle, try)
import Control.Monad (filterM, unless)
import Data.Bifunctor (first)
import Data.ByteString qualified as ByteString
import Data.Char (isAlphaNum, isAscii)
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple (Connection, Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.SQLite.Check (CopyError (..), checkCopyOf)
import Eselsohr.Store.SQLite.Internal.Files (createTemporary, fileName, nameText, openRegular, pathStatus)
import Eselsohr.Store.SQLite.Internal.Steps (attempt, inOrder)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, OpenError (..), collectionPath, directoryPath, withExistingFile, withPatience)
import Eselsohr.Store.SQLite.Wait (Wait (..), whileBlocked)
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

-- | Pass a handle at the start of the copy to the callback, which must not keep it.
withBackup :: Wait -> CollectionDirectory -> CollectionId -> (Handle -> IO a) -> IO (Either BackupError a)
withBackup wait directory collection =
    withRebuiltCopy (directoryPath directory) collection (copyRecovered wait directory collection)

{- | Make the copy in the first directory, whose absolute path contains no links.

Somebody who can write to the collections directory could place files there that make SQLite change others, such as a journal that names a file, which SQLite then deletes.
So SQLite only opens the copy.
-}
withSeparateBackup :: OsPath -> Wait -> CollectionDirectory -> CollectionId -> (Handle -> IO a) -> IO (Either BackupError a)
withSeparateBackup temporary wait directory collection =
    withRebuiltCopy temporary collection (whileBlocked wait (== Left (NotOpened Busy)) . copyBytes (collectionPath directory collection))

-- | Pass a connection to the copy to the callback, which must not keep it.
withCheckedCopy :: Wait -> CollectionDirectory -> CollectionId -> (Connection -> IO (Either BackupError a)) -> IO (Either BackupError a)
withCheckedCopy wait directory collection use =
    copyChecked (directoryPath directory) collection (copyRecovered wait directory collection) (const use)

withRebuiltCopy :: OsPath -> CollectionId -> (Handle -> IO (Either BackupError ())) -> (Handle -> IO a) -> IO (Either BackupError a)
withRebuiltCopy temporary collection fill use = copyChecked temporary collection fill $ \file copy -> do
    rebuilt <- inOrder [avoidJournal copy, databaseStep (Right () <$ SQL.execute_ copy "VACUUM"), check file collection copy]
    case rebuilt of
        Left err -> pure (Left err)
        Right () -> hSeek file AbsoluteSeek 0 >> Right <$> use file

-- | Let the action write the copy to a file in the directory, and use it if it is the one of this collection and passes the check.
copyChecked :: OsPath -> CollectionId -> (Handle -> IO (Either BackupError ())) -> (Handle -> Connection -> IO (Either BackupError a)) -> IO (Either BackupError a)
copyChecked temporary collection fill use = withEmptyFile temporary $ \path file -> do
    let removeName = attempt NotCopied (removeFile path)
    used <- withExistingFile path $ \copy -> do
        made <-
            inOrder
                [ removeName
                , -- SQLite may read nothing before this step, because it would remember the encoding and the schema of the empty file.
                  fill file
                , check file collection copy
                ]
        case made of
            Left err -> pure (Left err)
            Right () -> use file copy
    case used of
        Left _ -> Left NotCopied <$ removeName
        Right result -> pure result

withEmptyFile :: OsPath -> (OsPath -> Handle -> IO (Either BackupError a)) -> IO (Either BackupError a)
withEmptyFile directory use = bracket create (mapM_ (hClose . snd)) $ \case
    Left _ -> pure (Left NotCopied)
    Right (path, file) -> use path file
  where
    create = try @IOException (createTemporary (directory </> fileName "backup") (fileName ".tmp"))

-- | The files that 'withEmptyFile' created and a killed backup left behind before it removed the name.
leftoverCopies :: OsPath -> IO [OsPath]
leftoverCopies directory = listDirectory directory >>= filterM isEmpty . map (directory </>) . filter named
  where
    named name = any isRandom (nameText name >>= Text.stripPrefix "backup" >>= Text.stripSuffix ".tmp")
    isRandom part = Text.length part == 6 && Text.all (\c -> isAscii c && isAlphaNum c) part
    isEmpty path = (\status -> isRegularFile status && fileSize status == 0) <$> pathStatus path

-- | SQLite would look for a journal by the name that the file no longer has. Nobody needs an unfinished copy after a power loss.
avoidJournal :: Connection -> IO (Either BackupError ())
avoidJournal copy = databaseStep $ do
    journal <- SQL.query_ copy "PRAGMA main.journal_mode = OFF" :: IO [Only Text]
    SQL.execute_ copy "PRAGMA main.synchronous = OFF"
    pure (unless (journal == [Only "off"]) (Left NotCopied))

-- | Let SQLite open the collection before each attempt to copy it, because another write can be interrupted in between.
copyRecovered :: Wait -> CollectionDirectory -> CollectionId -> Handle -> IO (Either BackupError ())
copyRecovered wait directory collection copy =
    whileBlocked wait (`elem` [Left (NotOpened Busy), Left Interrupted]) $ inOrder [recover, copyBytes (collectionPath directory collection) copy]
  where
    recover = first NotOpened <$> withPatience wait{waitSeconds = 0} directory collection (const (pure ()))

{- | Copy the file without SQLite, but under the same lock as one of its readers, so that no connection can write to the file meanwhile.
A journal that starts with something else than a zero then belongs to an interrupted write, or to an unfinished one of a program that doesn’t synchronize it, because SQLite otherwise only begins it like this under its exclusive lock.
-}
copyBytes :: OsPath -> Handle -> IO (Either BackupError ())
copyBytes path copy = bracket (try @IOException (openStored path)) (mapM_ (hClose . snd)) $ \case
    Left err -> pure (Left (NotOpened (if isDoesNotExistError err then Missing else Unavailable)))
    Right (descriptor, stored) -> inOrder [lockShared descriptor, checkJournal, copied stored]
  where
    openStored file = openRegular file ReadOnly defaultFileFlags
    checkJournal = do
        begun <- try @IOException (bracket (snd <$> openStored (path <> fileName "-journal")) hClose (`ByteString.hGet` 1))
        pure $ case begun of
            Left err -> unless (isDoesNotExistError err) (Left (NotOpened Unavailable))
            Right start -> unless (ByteString.all (== 0) start) (Left Interrupted)
    copied stored = attempt NotCopied (copyRest stored copy)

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

databaseStep :: IO (Either BackupError ()) -> IO (Either BackupError ())
databaseStep = handle (\(_ :: SQL.SQLError) -> pure (Left NotCopied))
