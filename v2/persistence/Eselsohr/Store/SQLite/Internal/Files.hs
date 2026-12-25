{- |
Module      : Eselsohr.Store.SQLite.Internal.Files
Description : Opening, creating, synchronizing, and removing files

A restored collection and a stored backup are first written to a file with another name, which 'synchronize' completes before it is renamed.
-}
module Eselsohr.Store.SQLite.Internal.Files
    ( openRegular
    , createPrivate
    , exists
    , removeFiles
    , journals
    , withJournals
    , synchronize
    , synchronizeDirectory
    ) where

import Control.Exception (bracket, catch, onException, throwIO, try)
import Control.Monad (unless)
import GHC.IO.Exception (IOErrorType (..), IOException (..))
import System.Directory (removeFile)
import System.IO (Handle)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (getFdStatus, getSymbolicLinkStatus, isRegularFile, ownerReadMode, ownerWriteMode, unionFileModes)
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, fdToHandle, openFd)
import System.Posix.Types (Fd)
import System.Posix.Unistd (fileSynchronise)

-- | Open a regular file and nothing else. The descriptor is the one of the handle, which closes it. Without 'nonBlock', a named pipe in its place would stop the command forever.
openRegular :: FilePath -> OpenMode -> OpenFileFlags -> IO (Fd, Handle)
openRegular path mode flags = do
    descriptor <- openFd path mode flags{nofollow = True, cloexec = True, nonBlock = True}
    (`onException` closeFd descriptor) $ do
        status <- getFdStatus descriptor
        if isRegularFile status then (descriptor,) <$> fdToHandle descriptor else ioError (userError "This is not a regular file.")

-- | Create a file that only its owner can read and write, and fail if something is at the path.
createPrivate :: FilePath -> IO Handle
createPrivate path = openFd path ReadWrite flags >>= fdToHandle
  where
    flags = defaultFileFlags{exclusive = True, creat = Just (unionFileModes ownerReadMode ownerWriteMode)}

-- | Something is at the path, even if it is a link without a target. A path that can’t be examined counts too.
exists :: FilePath -> IO Bool
exists path = either (not . isDoesNotExistError) (const True) <$> try (getSymbolicLinkStatus path)

-- | Remove the files that exist.
removeFiles :: [FilePath] -> IO ()
removeFiles = mapM_ $ \path -> removeFile path `catch` \err -> unless (isDoesNotExistError err) (throwIO err)

-- | A database at the path and its 'journals'.
withJournals :: FilePath -> [FilePath]
withJournals path = path : journals path

-- | The files in which SQLite looks for changes of the database at the path: its journal, or a write-ahead log and the index of it.
journals :: FilePath -> [FilePath]
journals path = map (path <>) ["-journal", "-wal", "-shm"]

-- | Wait until the contents of a file, or the names in a directory, are stored.
synchronize :: FilePath -> IO ()
synchronize path = bracket (openFd path ReadOnly defaultFileFlags) closeFd fileSynchronise

-- | Wait until the names in a directory are stored, if its file system offers this. Some network file systems don’t.
synchronizeDirectory :: FilePath -> IO ()
synchronizeDirectory path = synchronize path `catch` \err -> unless (ioe_type err == InvalidArgument) (throwIO err)
