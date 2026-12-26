{- |
Module      : Eselsohr.Web.UnixSocket
Description : A Unix socket that the server listens on

'withUnixSocket' listens at a path, where only the user and the group of the socket can connect, while an action runs.
Whatever prevents this is thrown as an 'IOError' that names the path.
The path has to be one that "Eselsohr.Config" accepts, because @network@ calls 'error' for a longer one.

The socket stays when the process ends, but refuses every connection, and only such an abandoned socket is replaced.
On macOS, a socket with too many waiting connections refuses further ones too, and is therefore taken for an abandoned one.
On every system, the same applies to one that doesn’t listen yet, so of two servers that start at the same moment, one can replace the socket of the other.
Whoever can write to the directory of the socket can replace it, so this should only be the user of the server.

> withUnixSocket "/run/eselsohr/socket" (\socket -> runSettingsSocket settings socket app)
-}
module Eselsohr.Web.UnixSocket (withUnixSocket) where

import Control.Exception (bracket, try, tryJust)
import Control.Monad (guard)
import Foreign.C.Error (Errno (..), eCONNREFUSED)
import GHC.IO.Exception (ioe_errno)
import Network.Socket hiding (bind)
import Network.Socket.Address (bind)
import System.IO.Error (alreadyInUseErrorType, ioeSetErrorString, ioeSetFileName, isDoesNotExistError, mkIOError, modifyIOError)
import System.OsPath (OsPath, toChar, unpack)
import System.OsString.Internal.Types (getOsString)
import System.Posix.Files.PosixString (getSymbolicLinkStatus, isSocket, removeLink, setFileMode)

withUnixSocket :: OsPath -> (Socket -> IO a) -> IO a
withUnixSocket path use =
    withStreamSocket $ \listener -> do
        modifyIOError (`ioeSetFileName` characters path) $ do
            removeAbandoned path
            -- The 'bind' of "Network.Socket" would remove any file that appeared here since the check.
            bind listener (SockAddrUnix (characters path))
            -- Nobody can connect before the socket listens, so the mode is set first.
            setFileMode (getOsString path) 0o660
            listen listener waitingConnections
        use listener
  where
    -- The number that Warp chooses for a port. The operating system reduces it to its own limit.
    waitingConnections = max 2048 maxListenQueue

-- | Remove a socket that nobody listens on, and fail if the path is occupied by anything else.
removeAbandoned :: OsPath -> IO ()
removeAbandoned path = do
    found <- tryJust (guard . isDoesNotExistError) (getSymbolicLinkStatus (getOsString path))
    case found of
        Left () -> pure ()
        Right status
            | isSocket status -> do
                connected <- try (withStreamSocket (\probe -> connect probe (SockAddrUnix (characters path))))
                case connected of
                    Right () -> occupied "another process listens there"
                    Left err
                        | isRefused err -> removeLink (getOsString path)
                        | otherwise -> ioError err
            | otherwise -> occupied "the file there is not a socket"
  where
    isRefused err = fmap Errno (ioe_errno err) == Just eCONNREFUSED
    occupied reason = ioError (ioeSetErrorString (mkIOError alreadyInUseErrorType "listen" Nothing Nothing) reason)

-- | A character for each byte of the path, because @network@ turns each character into one byte.
characters :: OsPath -> String
characters = map toChar . unpack

withStreamSocket :: (Socket -> IO a) -> IO a
withStreamSocket = bracket (socket AF_UNIX Stream defaultProtocol) close
