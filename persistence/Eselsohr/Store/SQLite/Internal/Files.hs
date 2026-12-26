{- |
Module      : Eselsohr.Store.SQLite.Internal.Files
Description : Opening, creating, synchronizing, and removing files

A path is the bytes that the operating system uses, whether or not they are UTF-8.
So 'fileName' converts only names that Eselsohr chose, and 'nameText' gives nothing for a name that isn’t UTF-8.

A restored collection and a stored backup are first written to a file with another name, which 'synchronize' completes before it is renamed.
-}
module Eselsohr.Store.SQLite.Internal.Files
    ( -- * Paths
      fileName
    , nameText
    , pathBytes

      -- * Files
    , openRegular
    , createPrivate
    , createTemporary
    , pathStatus
    , exists
    , removeFiles
    , journals
    , withJournals
    , synchronize
    , synchronizeDirectory
    ) where

import Control.Exception (bracket, catch, finally, onException, throwIO, try)
import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Short (fromShort)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.IO.Exception (IOErrorType (..), IOException (..))
import System.Directory.OsPath (removeFile)
import System.IO (Handle)
import System.IO.Error (isDoesNotExistError)
import System.OsPath (OsPath, decodeUtf, unsafeEncodeUtf)
import System.OsString.Internal.Types (OsString (..), PosixString (..))
import System.Posix.Files.PosixString (FileStatus, getFdStatus, getSymbolicLinkStatus, isRegularFile, ownerReadMode, ownerWriteMode, unionFileModes)
import System.Posix.IO.PosixString (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, fdToHandle, openFd)
import System.Posix.Temp.PosixString (mkstemps)
import System.Posix.Types (Fd)
import System.Posix.Unistd (fileSynchronise)

------------------------------------------------------------------------
-- Paths
------------------------------------------------------------------------

-- | This can’t fail, because every text has an encoding as UTF-8.
fileName :: Text -> OsPath
fileName = unsafeEncodeUtf . Text.unpack

-- | The text of a name, or 'Nothing' if it isn’t UTF-8, so that no two names have the same text.
nameText :: OsPath -> Maybe Text
nameText = fmap Text.pack . decodeUtf

pathBytes :: OsPath -> ByteString
pathBytes = fromShort . getPosixString . getOsString

------------------------------------------------------------------------
-- Files
------------------------------------------------------------------------

-- | Open a regular file and nothing else. Closing the handle also closes the descriptor. Without 'nonBlock', a named pipe in its place would stop the command forever.
openRegular :: OsPath -> OpenMode -> OpenFileFlags -> IO (Fd, Handle)
openRegular path mode flags = do
    descriptor <- openFd (getOsString path) mode flags{nofollow = True, cloexec = True, nonBlock = True}
    (`onException` closeFd descriptor) $ do
        status <- getFdStatus descriptor
        if isRegularFile status then (descriptor,) <$> fdToHandle descriptor else ioError (userError "This is not a regular file.")

-- | Create a file that only its owner can read and write, and fail if something is at the path.
createPrivate :: OsPath -> IO Handle
createPrivate path = do
    descriptor <- openFd (getOsString path) ReadWrite flags
    fdToHandle descriptor `onException` (removeFile path `finally` closeFd descriptor)
  where
    flags = defaultFileFlags{exclusive = True, creat = Just (unionFileModes ownerReadMode ownerWriteMode)}

-- | Like 'createPrivate', with six letters or digits between the two parts of the path that no other file has.
createTemporary :: OsPath -> OsPath -> IO (OsPath, Handle)
createTemporary start end = first OsString <$> mkstemps (getOsString start) (getOsString end)

-- | The status of a link instead of its target.
pathStatus :: OsPath -> IO FileStatus
pathStatus = getSymbolicLinkStatus . getOsString

-- | Something is at the path, even if it is a link without a target. A path that can’t be examined counts too.
exists :: OsPath -> IO Bool
exists path = either (not . isDoesNotExistError) (const True) <$> try (pathStatus path)

removeFiles :: [OsPath] -> IO ()
removeFiles = mapM_ $ \path -> removeFile path `catch` \err -> unless (isDoesNotExistError err) (throwIO err)

withJournals :: OsPath -> [OsPath]
withJournals path = path : journals path

-- | The files in which SQLite looks for changes of a database: its journal, or a write-ahead log and the index of it.
journals :: OsPath -> [OsPath]
journals path = map ((path <>) . fileName) ["-journal", "-wal", "-shm"]

-- | Wait until the contents of a file, or the names in a directory, are stored.
synchronize :: OsPath -> IO ()
synchronize path = bracket (openFd (getOsString path) ReadOnly defaultFileFlags) closeFd fileSynchronise

-- | Like 'synchronize', but do nothing if the file system can’t do this for a directory, as some network file systems.
synchronizeDirectory :: OsPath -> IO ()
synchronizeDirectory path = synchronize path `catch` \err -> unless (ioe_type err == InvalidArgument) (throwIO err)
