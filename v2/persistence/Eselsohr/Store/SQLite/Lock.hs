{- |
Module      : Eselsohr.Store.SQLite.Lock
Description : Locking the collections directory between processes

SQLite orders the transactions of several processes, but it doesn’t notice when one of them replaces or removes the file of a collection.
Every command therefore locks the empty file @lock@ in the collections directory before it opens a collection.

'holdSharedLock' is for commands that only use transactions or create collections, and any number of them can run at once.
'holdExclusiveLock' is for commands that replace or remove files, and excludes every other command.
It returns an t'ExclusiveLock', which nothing else can make, so a function that takes one, and gets the directory from it with 'lockedDirectory', can’t be called without the lock.

'holdSharedLock' returns an action that tells whether the path of the directory still leads to the locked file, for a server that runs while the directory can be removed, replaced, or unmounted.

Both hold the lock until the process ends and offer no earlier release.
When a signal stops the server, it doesn’t wait for its last requests, which can still use a collection until then.

Neither function waits: if another command prevents the lock, the result is 'LockHeld'.
A directory that belongs to another user is a 'ForeignDirectory' before anything is created there, because this user couldn’t open the new files.
The operating system releases the lock when the process ends for any reason, so a crash leaves nothing to repair.

The first command creates the file, readable and writable by its owner alone, and none changes or removes it, since a command that then created a new one would hold another lock.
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
import Eselsohr.Store.SQLite.Open (CollectionDirectory, directoryPath)
import Foreign.StablePtr (newStablePtr)
import GHC.IO.Handle (LockMode (..), hTryLock)
import System.FilePath ((</>))
import System.IO (Handle, hClose)
import System.IO.Error (isAlreadyInUseError)
import System.Posix.Files (FileStatus, deviceID, fileID, fileOwner, getFdStatus, getFileStatus, getSymbolicLinkStatus, isRegularFile, ownerReadMode, ownerWriteMode, unionFileModes)
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, fdToHandle, openFd)
import System.Posix.User (getEffectiveUserID)

-- | 'ForeignDirectory' reports a directory of another user, 'LockHeld' a lock of another command, and 'LockUnavailable' a file that can’t be opened or locked.
data LockError = ForeignDirectory | LockHeld | LockUnavailable
    deriving stock (Eq, Show)

{- | The action returns 'False' if the path leads to another lock file or to none.
The locked file stays open, so no other file can get its number in the meantime.
-}
holdSharedLock :: CollectionDirectory -> IO (Either LockError (IO Bool))
holdSharedLock directory = fmap isInPlace <$> hold SharedLock ReadOnly directory
  where
    isInPlace locked = either (const False) (sameFile locked) <$> try @IOException (getSymbolicLinkStatus (lockPath directory))
    sameFile one other = deviceID one == deviceID other && fileID one == fileID other

-- | A collections directory that no other command uses.
newtype ExclusiveLock = Locked CollectionDirectory

lockedDirectory :: ExclusiveLock -> CollectionDirectory
lockedDirectory (Locked directory) = directory

-- | Linux requires a file that is open for writing for this lock, although nothing is written.
holdExclusiveLock :: CollectionDirectory -> IO (Either LockError ExclusiveLock)
holdExclusiveLock directory = fmap (Locked directory <$) (hold ExclusiveLock ReadWrite directory)

-- | Return the status of the locked file, and keep its handle reachable forever, because GHC closes a forgotten one, which would release the lock.
hold :: LockMode -> OpenMode -> CollectionDirectory -> IO (Either LockError FileStatus)
hold lockMode openMode directory = do
    acquired <- acquire lockMode openMode directory
    case acquired of
        Left err -> pure (Left err)
        Right (status, file) -> Right status <$ newStablePtr file

acquire :: LockMode -> OpenMode -> CollectionDirectory -> IO (Either LockError (FileStatus, Handle))
acquire lockMode openMode directory = handle (pure . Left . classify) $ do
    owner <- fileOwner <$> getFileStatus (directoryPath directory)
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

lockPath :: CollectionDirectory -> FilePath
lockPath directory = directoryPath directory </> "lock"

-- | Open the lock file, or create it with mode 0600. Without 'nonBlock', a named pipe in its place would stop the command forever.
openLockFile :: OpenMode -> FilePath -> IO (FileStatus, Handle)
openLockFile mode path = do
    descriptor <- openFd path mode flags
    ((,) <$> regularStatus descriptor <*> fdToHandle descriptor) `onException` closeFd descriptor
  where
    flags = defaultFileFlags{creat = Just (unionFileModes ownerReadMode ownerWriteMode), nofollow = True, cloexec = True, nonBlock = True}
    regularStatus descriptor = do
        status <- getFdStatus descriptor
        if isRegularFile status then pure status else ioError (userError "The lock is not a regular file.")
