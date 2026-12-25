{- |
Module      : Eselsohr.Web.SystemdSocket
Description : A socket that systemd passes to the server

'systemdSocket' takes over the socket of a systemd socket unit and returns it with its address.
systemd opens the socket, passes it as descriptor 3, and names the receiving process in the environment variable @LISTEN_PID@ and the number of sockets in @LISTEN_FDS@.
The caller supplies the lookup of these variables.
If this process doesn’t receive exactly one socket, an 'IOError' is thrown, because the descriptor would belong to something else.
-}
module Eselsohr.Web.SystemdSocket (systemdSocket) where

import Control.Monad (unless)
import Network.Socket (SockAddr, Socket, getSocketName, mkSocket, setNonBlockIfNeeded)
import System.IO.Error (doesNotExistErrorType, ioeSetErrorString, mkIOError)
import System.Posix.Process (getProcessID)

systemdSocket :: (String -> IO (Maybe String)) -> IO (SockAddr, Socket)
systemdSocket variable = do
    process <- getProcessID
    receiver <- variable "LISTEN_PID"
    number <- variable "LISTEN_FDS"
    unless (receiver == Just (show process) && number == Just "1") . ioError $
        ioeSetErrorString (mkIOError doesNotExistErrorType "listen" Nothing Nothing) "systemd has to pass exactly one socket"
    setNonBlockIfNeeded descriptor
    listener <- mkSocket descriptor
    address <- getSocketName listener
    pure (address, listener)
  where
    descriptor = 3
