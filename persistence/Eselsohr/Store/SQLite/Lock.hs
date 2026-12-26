{- |
Module      : Eselsohr.Store.SQLite.Lock
Description : Locking the collections directory between processes

SQLite orders the transactions of several processes, but it doesn’t notice when one of them replaces or removes the file of a collection.
Every command therefore locks the empty file @lock@ in the collections directory before it opens a collection.

'holdSharedLock' is for commands that only use transactions or create collections, and 'holdExclusiveLock' for those that replace or remove files.
A function that takes an t'ExclusiveLock' can’t be called without the lock, because only 'holdExclusiveLock' makes one.

Neither function waits, and both hold the lock until the process ends, also by a crash.
They offer no earlier release, because a request that a stopping server can’t cancel in time can still use a collection until then.

No command changes or removes the lock file, since one that then created a new one would hold another lock.
Later versions of Eselsohr have to use the same file and 'hTryLock' too, or they wouldn’t notice this one.
Other programs, such as the @sqlite3@ shell, ignore the lock.
-}
module Eselsohr.Store.SQLite.Lock
    ( LockError (..)
    , holdSharedLock
    , ExclusiveLock
    , lockedDirectory
    , holdExclusiveLock
    ) where

import Control.Exception (IOException, handle, onException, try)
import Eselsohr.Store.SQLite.Internal.Files (fileName, openRegular, pathStatus)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, directoryPath)
import Foreign.StablePtr (newStablePtr)
import GHC.IO.Handle (LockMode (..), hTryLock)
import System.IO (Handle, hClose)
import System.IO.Error (isAlreadyInUseError)
import System.OsPath (OsPath, (</>))
import System.OsString.Internal.Types (getOsString)
import System.Posix.Files.PosixString (FileStatus, deviceID, fileID, fileOwner, getFdStatus, getFileStatus, ownerReadMode, ownerWriteMode, unionFileModes)
import System.Posix.IO.PosixString (OpenFileFlags (..), OpenMode (..), defaultFileFlags)
import System.Posix.User (getEffectiveUserID)

-- | 'ForeignDirectory' reports a directory of another user, who couldn’t open the files that this command would create there, 'LockHeld' a lock of another command, and 'LockUnavailable' a file that can’t be opened or locked.
data LockError = ForeignDirectory | LockHeld | LockUnavailable
    deriving stock (Eq, Show)

{- | The action tells whether the path of the directory still leads to the locked file, because the directory can be removed, replaced, or unmounted while the server runs.
The locked file stays open, so no other file can get its number in the meantime.
-}
holdSharedLock :: CollectionDirectory -> IO (Either LockError (IO Bool))
holdSharedLock directory = fmap isInPlace <$> hold SharedLock ReadOnly directory
  where
    isInPlace locked = either (const False) (sameFile locked) <$> try @IOException (pathStatus (lockPath directory))
    sameFile one other = deviceID one == deviceID other && fileID one == fileID other

newtype ExclusiveLock = Locked CollectionDirectory

lockedDirectory :: ExclusiveLock -> CollectionDirectory
lockedDirectory (Locked directory) = directory

-- | Linux requires a file that is open for writing for this lock, although nothing is written.
holdExclusiveLock :: CollectionDirectory -> IO (Either LockError ExclusiveLock)
holdExclusiveLock directory = fmap (Locked directory <$) (hold ExclusiveLock ReadWrite directory)

-- | Keep the handle of the locked file reachable forever, because GHC closes a forgotten one, which would release the lock.
hold :: LockMode -> OpenMode -> CollectionDirectory -> IO (Either LockError FileStatus)
hold lockMode openMode directory = do
    acquired <- acquire lockMode openMode directory
    case acquired of
        Left err -> pure (Left err)
        Right (status, file) -> Right status <$ newStablePtr file

acquire :: LockMode -> OpenMode -> CollectionDirectory -> IO (Either LockError (FileStatus, Handle))
acquire lockMode openMode directory = handle (pure . Left . classify) $ do
    owner <- fileOwner <$> getFileStatus (getOsString (directoryPath directory))
    user <- getEffectiveUserID
    if owner == user
        then openLockFile openMode (lockPath directory) >>= tryLock
        else pure (Left ForeignDirectory)
  where
    tryLock opened@(_, file) = do
        locked <- hTryLock file lockMode `onException` hClose file
        if locked then pure (Right opened) else Left LockHeld <$ hClose file

    -- Within one process, GHC itself refuses to open a file that is already open if one of the two could write to it.
    classify :: IOException -> LockError
    classify exception = if isAlreadyInUseError exception then LockHeld else LockUnavailable

lockPath :: CollectionDirectory -> OsPath
lockPath directory = directoryPath directory </> fileName "lock"

openLockFile :: OpenMode -> OsPath -> IO (FileStatus, Handle)
openLockFile mode path = do
    (descriptor, file) <- openRegular path mode defaultFileFlags{creat = Just (unionFileModes ownerReadMode ownerWriteMode)}
    (,file) <$> getFdStatus descriptor `onException` hClose file
