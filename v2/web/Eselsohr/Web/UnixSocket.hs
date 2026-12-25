{- |
Module      : Eselsohr.Web.UnixSocket
Description : A Unix socket that the server listens on

'withUnixSocket' creates a socket at a path, which only the user and the group of the socket can connect to, and listens there while an action runs.
Whatever prevents this is thrown as an 'IOError' that names the path.
The path has to be one that "Eselsohr.Config" accepts, because @network@ calls 'error' for a longer one.

The socket stays when the process ends, but nothing listens there anymore, and the operating system refuses every connection.
Only such an abandoned socket is replaced.
If a connection succeeds or fails for another reason, for example because too many others wait, or if the path leads to another kind of file, the path belongs to someone else and stays as it is.
On macOS, a socket with too many waiting connections refuses further ones too, and is therefore taken for an abandoned one.

Whoever can write to the directory of the socket can replace it, so this should only be the user of the server.
A socket that doesn’t listen yet looks abandoned too, so of two servers that start at the same moment, one can still replace the socket of the other.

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
import System.Posix.Files (getSymbolicLinkStatus, isSocket, removeLink, setFileMode)

withUnixSocket :: FilePath -> (Socket -> IO a) -> IO a
withUnixSocket path use =
    withStreamSocket $ \listener -> do
        modifyIOError (`ioeSetFileName` path) $ do
            removeAbandoned path
            -- The 'bind' of "Network.Socket" would remove any file that appeared here since the check.
            bind listener (SockAddrUnix path)
            -- The mode has to be set before the socket listens, because nobody can connect earlier.
            setFileMode path 0o660
            listen listener waitingConnections
        use listener
  where
    -- The number that Warp chooses for a port. The operating system reduces it to its own limit.
    waitingConnections = max 2048 maxListenQueue

-- | Remove a socket that nobody listens on, and fail if the path is occupied by anything else.
removeAbandoned :: FilePath -> IO ()
removeAbandoned path = do
    found <- tryJust (guard . isDoesNotExistError) (getSymbolicLinkStatus path)
    case found of
        Left () -> pure ()
        Right status
            | isSocket status -> do
                connected <- try (withStreamSocket (\probe -> connect probe (SockAddrUnix path)))
                case connected of
                    Right () -> occupied "another process listens there"
                    Left err
                        | isRefused err -> removeLink path
                        | otherwise -> ioError err
            | otherwise -> occupied "the file there is not a socket"
  where
    isRefused err = fmap Errno (ioe_errno err) == Just eCONNREFUSED
    occupied reason = ioError (ioeSetErrorString (mkIOError alreadyInUseErrorType "listen" Nothing Nothing) reason)

withStreamSocket :: (Socket -> IO a) -> IO a
withStreamSocket = bracket (socket AF_UNIX Stream defaultProtocol) close
