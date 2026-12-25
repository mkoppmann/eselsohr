{- |
Module      : Websites
Description : Invented websites on local ports

'withListener' runs a function for each connection to a port on 127.0.0.1, one after the other, for which 'unencrypted', 'encrypted', and 'encryptedAsking' make one from a t'Conversation'.
'withWebsite' and 'withTlsWebsite' send a greeting to each connection, and 'withPages' and 'withTlsPages' answer requests and record them.
'withTlsWebsite' also records the server names that its clients ask for.

No test can start a listener with a public address, so in an 'internet', every connection to a public address leads to the port of such a website, and lookups are answered from a table.
Everything between the lookup and the connection is the code that production uses.
'recording' adds a record of the addresses that were connected to, which also works for the network of the system.

'openDescriptors' counts the open descriptors of the process, which only makes sense while no other test runs.
'waitUntil' repeats a check until it succeeds, without a limit of its own.
-}
module Websites
    ( -- * Websites
      greeting
    , withListener
    , withWebsite
    , withTlsWebsite
    , Conversation
    , unencrypted
    , encrypted
    , encryptedAsking
    , withPages
    , withTlsPages

      -- * The way to them
    , internet
    , recording

      -- * State of a test
    , openDescriptors
    , waitUntil
    ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception (Handler (..), IOException, bracket, catches)
import Control.Monad (forever, unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (traverse_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Eselsohr.Fetch.Address (Address (..), publicAddress)
import Eselsohr.Fetch.Network (Network (..), openAddress)
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import Network.TLS qualified as TLS
import System.Directory (listDirectory)

------------------------------------------------------------------------
-- Websites
------------------------------------------------------------------------

greeting :: ByteString
greeting = "welcome"

-- | An error of a connection, for example because the client closed it, only ends this connection.
withListener :: (Socket -> IO ()) -> (PortNumber -> IO a) -> IO a
withListener handler use =
    bracket (socket AF_INET Stream defaultProtocol) close $ \listener -> do
        bind listener (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
        listen listener 16
        port <- socketPort listener
        withAsync (accepting listener) (const (use port))
  where
    accepting listener = forever $ bracket (accepted listener) close handler `catches` [Handler (ignore @IOException), Handler (ignore @TLS.TLSException)]
    accepted listener = fst <$> accept listener
    ignore :: e -> IO ()
    ignore = const (pure ())

withWebsite :: (PortNumber -> IO a) -> IO a
withWebsite = withListener (unencrypted (\_ send -> send greeting))

-- | The function also gets the server names that clients asked for so far, with 'Nothing' for a client that sent none.
withTlsWebsite :: TLS.Credential -> (PortNumber -> IO [Maybe String] -> IO a) -> IO a
withTlsWebsite credential use = do
    names <- newIORef []
    let record name = atomicModifyIORef' names (\seen -> (name : seen, ()))
    withListener (encrypted credential record (\_ send -> send greeting)) (\port -> use port (reverse <$> readIORef names))

-- | What a website does with the actions that receive and send a chunk.
type Conversation = IO ByteString -> (ByteString -> IO ()) -> IO ()

unencrypted :: Conversation -> Socket -> IO ()
unencrypted talk connection = talk (recv connection 4096) (sendAll connection)

-- | The function runs with the server name that the client asks for.
encrypted :: TLS.Credential -> (Maybe String -> IO ()) -> Conversation -> Socket -> IO ()
encrypted = encryptedWith id

-- | Like 'encrypted', but ask the client for a certificate, and accept that it has none.
encryptedAsking :: TLS.Credential -> (Maybe String -> IO ()) -> Conversation -> Socket -> IO ()
encryptedAsking = encryptedWith $ \parameters ->
    parameters
        { TLS.serverWantClientCert = True
        , TLS.serverHooks = (TLS.serverHooks parameters){TLS.onClientCertificate = const (pure TLS.CertificateUsageAccept)}
        }

encryptedWith :: (TLS.ServerParams -> TLS.ServerParams) -> TLS.Credential -> (Maybe String -> IO ()) -> Conversation -> Socket -> IO ()
encryptedWith change credential named talk connection = do
    context <- TLS.contextNew connection (change parameters)
    TLS.handshake context
    talk (TLS.recvData context) (TLS.sendData context . Lazy.fromStrict)
    TLS.bye context
  where
    parameters =
        TLS.defaultParamsServer
            { TLS.serverShared = TLS.defaultShared{TLS.sharedCredentials = TLS.Credentials [credential]}
            , TLS.serverHooks = TLS.defaultServerHooks{TLS.onServerNameIndication = \name -> mempty <$ named name}
            , TLS.serverDebug = TLS.defaultDebugParams{TLS.debugKeyLogger = const (pure ())}
            }

-- | Answer each request with the chunks that a function returns for it, and record the requests.
withPages :: (ByteString -> [ByteString]) -> (PortNumber -> IO [ByteString] -> IO a) -> IO a
withPages = answering unencrypted

withTlsPages :: TLS.Credential -> (ByteString -> [ByteString]) -> (PortNumber -> IO [ByteString] -> IO a) -> IO a
withTlsPages credential = answering (encrypted credential (const (pure ())))

answering :: (Conversation -> Socket -> IO ()) -> (ByteString -> [ByteString]) -> (PortNumber -> IO [ByteString] -> IO a) -> IO a
answering connected answer use = do
    requests <- newIORef []
    let respond receive send = do
            request <- untilBlankLine receive ""
            atomicModifyIORef' requests (\seen -> (request : seen, ()))
            traverse_ send (answer request)
    withListener (connected respond) (\port -> use port (reverse <$> readIORef requests))
  where
    untilBlankLine receive received
        | "\r\n\r\n" `ByteString.isSuffixOf` received = pure received
        | otherwise = do
            chunk <- receive
            if ByteString.null chunk then pure received else untilBlankLine receive (received <> chunk)

------------------------------------------------------------------------
-- The way to them
------------------------------------------------------------------------

internet :: [(Text, [Address])] -> PortNumber -> Network
internet answers port =
    Network
        { resolveHost = \host -> maybe (ioError (userError "unknown host")) pure (lookup host answers)
        , serverAddressesFor = const (pure [])
        , openConnection = \_ _ -> openAddress (IPv4 127 0 0 1) port
        }

-- | The network and an action that returns the addresses and ports to which connections were attempted, in their order.
recording :: Network -> IO (Network, IO [(Address, PortNumber)])
recording network = do
    attempts <- newIORef []
    let open address port = do
            atomicModifyIORef' attempts (\seen -> ((publicAddress address, port) : seen, ()))
            openConnection network address port
    pure (network{openConnection = open}, reverse <$> readIORef attempts)

------------------------------------------------------------------------
-- State of a test
------------------------------------------------------------------------

openDescriptors :: IO Int
openDescriptors = length <$> listDirectory "/dev/fd"

waitUntil :: IO Bool -> IO ()
waitUntil condition = condition >>= \met -> unless met (threadDelay 1000 >> waitUntil condition)
