{- |
Module      : RunningServer
Description : Using the server while it runs, and ending it

'serving' is enough for most tests. It fails if the server writes anything except its start message.
-}
module RunningServer
    ( -- * Servers
      serving
    , servingOn
    , servingAs
    , Server (..)
    , serverOn
    , freePort
    , loopbackAddress
    , passingSocket
    , places

      -- * Ending a process
    , stop
    , kill
    , signal

      -- * Requests
    , ownerPage
    , visit
    , statusesOf
    , add
    , additionOf
    , post
    , connecting
    ) where

import Control.Exception (bracketOnError)
import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Text.Encoding (encodeUtf8)
import Eselsohr.Store.SQLite.Bearer (Bearer, renderBearer)
import Executable
import Network.Socket (Family (..), PortNumber, SockAddr (..), Socket, SocketType (..), close, connect, defaultProtocol, socket, tupleToHostAddress)
import Network.Wai.Handler.Warp (openFreePort)
import RawHttp (Exchange (..), exchange, request)
import System.Exit (ExitCode (..))
import System.Posix.Signals (Signal, sigKILL, signalProcess)
import System.Process (CmdSpec (..), CreateProcess (..), ProcessHandle, getPid, terminateProcess, waitForProcess, withCreateProcess)
import Test.Tasty.HUnit (assertFailure, (@?=))

------------------------------------------------------------------------
-- Servers
------------------------------------------------------------------------

-- | Use the server on this port while it runs with this data directory. The start, the use, and the end together have the time of 'within'.
serving :: FilePath -> PortNumber -> IO a -> IO a
serving directory = servingOn directory . serverOn . loopbackAddress

-- | The same for a server with its own settings.
servingOn :: FilePath -> Server -> IO a -> IO a
servingOn directory server use = do
    (result, written) <- servingAs directory server use
    result <$ (written @?= ("", ""))

-- | The same, and return what the server wrote to standard output and, after its start message, to standard error.
servingAs :: FilePath -> Server -> IO a -> IO (a, (ByteString, ByteString))
servingAs directory server use = do
    command <- serverCommand server <$> executable (listenAddress (serverListener server) : dataDirectory directory : publicOrigin : authority directory : serverVariables server) ["serve"]
    within "the test with the server did not end in time" . withCreateProcess command $ \_ output errors process -> case (output, errors) of
        (Just output', Just errors') -> do
            forM_ (serverWarnings server <> ["Eselsohr listens on " <> Char8.pack (serverAddress server) <> " for https://example.org."]) $ \expected ->
                within "the server did not start in time" (Char8.hGetLine errors') >>= (@?= expected)
            result <- use
            serverEnd server process
            _ <- waitForProcess process
            written <- (,) <$> ByteString.hGetContents output' <*> ByteString.hGetContents errors'
            pure (result, written)
        _ -> assertFailure "the server has no pipes"

data Server = Server
    { serverListener :: String
    -- ^ Where it has to listen, as the value of the variable.
    , serverAddress :: String
    -- ^ The address in its start message.
    , serverVariables :: [(String, String)]
    -- ^ In addition to those that every server needs.
    , serverWarnings :: [ByteString]
    -- ^ The lines that it writes to standard error before its start message.
    , serverEnd :: ProcessHandle -> IO ()
    -- ^ How to end it after its use, or a test of the end itself.
    , serverCommand :: CreateProcess -> CreateProcess
    -- ^ How to start the usual command.
    }

serverOn :: String -> Server
serverOn address = Server{serverListener = address, serverAddress = address, serverVariables = [], serverWarnings = [], serverEnd = stop, serverCommand = id}

-- | A port that was free a moment ago.
freePort :: IO PortNumber
freePort = do
    (port, reserved) <- openFreePort
    fromIntegral port <$ close reserved

loopbackAddress :: PortNumber -> String
loopbackAddress port = "127.0.0.1:" <> show port

-- | Let the process receive its standard input as systemd passes a socket, together with this number of sockets.
passingSocket :: String -> CreateProcess -> CreateProcess
passingSocket number command = case cmdspec command of
    RawCommand path arguments -> command{cmdspec = RawCommand "/bin/sh" (["-c", "export LISTEN_PID=$$ LISTEN_FDS=" <> number <> "; exec \"$0\" \"$@\" 3<&0 </dev/null", path] <> arguments)}
    ShellCommand _ -> command

-- | The number of connections that the server handles at once.
places :: Int
places = 200

------------------------------------------------------------------------
-- Ending a process
------------------------------------------------------------------------

stop :: ProcessHandle -> IO ()
stop process = terminateProcess process >> waitForProcess process >>= (@?= ExitSuccess)

kill :: ProcessHandle -> IO ()
kill process = signal sigKILL process >> waitForProcess process >>= (@?= ExitFailure (negate (fromIntegral sigKILL)))

signal :: Signal -> ProcessHandle -> IO ()
signal number process = getPid process >>= mapM_ (signalProcess number)

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

ownerPage :: Bearer -> ByteString
ownerPage owner = "/b/" <> encodeUtf8 (renderBearer owner)

visit :: PortNumber -> Bearer -> IO Exchange
visit port bearer = exchange port (request "GET" (ownerPage bearer) [] "")

statusesOf :: PortNumber -> [Bearer] -> IO [Int]
statusesOf port = mapM (fmap exchangeStatus . visit port)

-- | Add an article with this name as its title and in its URL.
add :: PortNumber -> Bearer -> ByteString -> IO Int
add port owner name = exchangeStatus <$> post port (ownerPage owner <> "/add") (additionOf name)

additionOf :: ByteString -> ByteString
additionOf name = "url=https%3A%2F%2Fexample.com%2F" <> name <> "&title=" <> name

post :: PortNumber -> ByteString -> ByteString -> IO Exchange
post port target body = exchange port (request "POST" target ["Content-Length: " <> Char8.pack (show (ByteString.length body))] body)

connecting :: PortNumber -> IO Socket
connecting port = bracketOnError (socket AF_INET Stream defaultProtocol) close $ \client ->
    client <$ connect client (SockAddrInet port (tupleToHostAddress (127, 0, 0, 1)))
