{- |
Module      : Eselsohr.Web.SystemdSocket
Description : A socket that systemd passes to the server

systemd passes the socket as descriptor 3 and names the receiving process in @LISTEN_PID@ and the number of sockets in @LISTEN_FDS@, which the given function looks up.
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
