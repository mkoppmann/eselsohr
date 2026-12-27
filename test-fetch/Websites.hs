{- |
Module      : Websites
Description : Invented websites on local ports

No test can start a listener with a public address, so in an 'internet', every connection to a public address leads to the port of an invented website, and lookups are answered from a table.
Everything between the lookup and the connection is the code that production uses.

'openDescriptors' only makes sense while no other test runs, and 'waitUntil' has no limit of its own.
-}
module Websites
    ( -- * Websites
      greeting
    , withListener
    , withWebsite
    , withTlsWebsite
    , closedPort
    , Conversation
    , unencrypted
    , encrypted
    , encryptedAsking
    , withPages
    , withTlsPages

      -- * The way to them
    , internet
    , unconnected
    , answering
    , lacking
    , website
    , website6
    , otherWebsite
    , ownAddress
    , eselsohr
    , recording
    , connectorOf

      -- * State of a test
    , openDescriptors
    , waitUntil
    , collecting
    , lasting
    ) where

import Assertions (valid)
import Certificates
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception (Handler (..), IOException, bracket, catches)
import Control.Monad (forever, unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (traverse_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Eselsohr.Fetch.Address (Address (..), publicAddress)
import Eselsohr.Fetch.Connect (Connector, newConnector)
import Eselsohr.Fetch.Network (Network (..), openAddress)
import Eselsohr.Fetch.Visit (OwnHost, parseOwnHost)
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import Network.TLS qualified as TLS
import System.Directory (listDirectory)

------------------------------------------------------------------------
-- Websites
------------------------------------------------------------------------

greeting :: ByteString
greeting = "welcome"

-- | Serve one connection after the other. The error of one, for example because the client closed it, only ends this connection.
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
    (record, requested) <- collecting
    let naming parameters = parameters{TLS.serverHooks = (TLS.serverHooks parameters){TLS.onServerNameIndication = \name -> mempty <$ record name}}
    withListener (encryptedWith naming credential (\_ send -> send greeting)) (`use` requested)

-- | A port at which nobody listens any more.
closedPort :: IO PortNumber
closedPort = withWebsite pure

-- | What a website does, given the actions that receive and send a chunk.
type Conversation = IO ByteString -> (ByteString -> IO ()) -> IO ()

unencrypted :: Conversation -> Socket -> IO ()
unencrypted talk connection = talk (recv connection 4096) (sendAll connection)

encrypted :: TLS.Credential -> Conversation -> Socket -> IO ()
encrypted = encryptedWith id

-- | A website that also asks for a certificate of the client.
encryptedAsking :: TLS.Credential -> Conversation -> Socket -> IO ()
encryptedAsking = encryptedWith $ \parameters ->
    parameters
        { TLS.serverWantClientCert = True
        , TLS.serverHooks = (TLS.serverHooks parameters){TLS.onClientCertificate = const (pure TLS.CertificateUsageAccept)}
        }

encryptedWith :: (TLS.ServerParams -> TLS.ServerParams) -> TLS.Credential -> Conversation -> Socket -> IO ()
encryptedWith change credential talk connection = do
    context <- TLS.contextNew connection (change parameters)
    TLS.handshake context
    talk (TLS.recvData context) (TLS.sendData context . Lazy.fromStrict)
    TLS.bye context
  where
    parameters =
        TLS.defaultParamsServer
            { TLS.serverShared = TLS.defaultShared{TLS.sharedCredentials = TLS.Credentials [credential]}
            , TLS.serverDebug = TLS.defaultDebugParams{TLS.debugKeyLogger = const (pure ())}
            }

-- | The function also gets the requests so far. The website answers each with what the first argument returns, and then ends the connection.
withPages :: (ByteString -> [ByteString]) -> (PortNumber -> IO [ByteString] -> IO a) -> IO a
withPages = withAnswers unencrypted

withTlsPages :: TLS.Credential -> (ByteString -> [ByteString]) -> (PortNumber -> IO [ByteString] -> IO a) -> IO a
withTlsPages = withAnswers . encrypted

withAnswers :: (Conversation -> Socket -> IO ()) -> (ByteString -> [ByteString]) -> (PortNumber -> IO [ByteString] -> IO a) -> IO a
withAnswers connected answer use = do
    (record, requests) <- collecting
    let respond receive send = do
            request <- untilBlankLine receive ""
            record request
            traverse_ send (answer request)
    withListener (connected respond) (`use` requests)
  where
    untilBlankLine receive received
        | "\r\n\r\n" `ByteString.isSuffixOf` received = pure received
        | otherwise = do
            chunk <- receive
            if ByteString.null chunk then pure received else untilBlankLine receive (received <> chunk)

------------------------------------------------------------------------
-- The way to them
------------------------------------------------------------------------

-- | Every connection to a public address reaches this port.
internet :: PortNumber -> Network
internet port = unconnected{openConnection = \_ _ -> openAddress (IPv4 127 0 0 1) port}

-- | The invented websites have their names, but there is no way to any address.
unconnected :: Network
unconnected =
    Network
        { resolveHost = \host -> maybe unknown pure (lookup host names)
        , serverAddressesFor = const (pure [])
        , openConnection = \_ _ -> ioError (userError "no route")
        }

-- | The end of @site.0xample@ is no hexadecimal number, so it is a name, while @0x09090909@ and @9.0x90909@ are other notations of 9.9.9.9.
names :: [(Text, NonEmpty Address)]
names =
    [ ("eselsohr.example", ownAddress :| [])
    , ("site.example", website :| [])
    , ("site.example.", website :| [])
    , ("site.0xample", website :| [])
    , ("other.example", otherWebsite :| [])
    , ("private.example", IPv4 192 168 0 1 :| [])
    , ("mixed.example", website :| [IPv4 192 168 0 1])
    , ("proxy.example", ownAddress :| [])
    , ("127.0.0.1", IPv4 127 0 0 1 :| [])
    , ("9.9.9.9", website :| [])
    , ("0x09090909", website :| [])
    , ("9.0x90909", website :| [])
    , ("[2606:4700:4700::1111]", website6 :| [])
    ]

-- | Only public addresses are of use here, because all others are refused at once. No test connects to them.
ownAddress, website, website6, otherWebsite :: Address
ownAddress = IPv4 1 1 1 1
website = IPv4 9 9 9 9
website6 = IPv6 0x2606 0x4700 0x4700 0 0 0 0 0x1111
otherWebsite = IPv4 9 9 9 10

eselsohr :: OwnHost
eselsohr = valid (parseOwnHost "eselsohr.example")

-- | Change the addresses of a host.
answering :: Text -> NonEmpty Address -> Network -> Network
answering changed addresses network = network{resolveHost = \host -> if host == changed then pure addresses else resolveHost network host}

-- | Forget a host.
lacking :: Text -> Network -> Network
lacking forgotten network = network{resolveHost = \host -> if host == forgotten then unknown else resolveHost network host}

unknown :: IO a
unknown = ioError (userError "unknown host")

-- | The action returns the connections that were attempted so far.
recording :: Network -> IO (Network, IO [(Address, PortNumber)])
recording network = do
    (record, attempts) <- collecting
    let open address port = record (publicAddress address, port) >> openConnection network address port
    pure (network{openConnection = open}, attempts)

-- | A connector that trusts 'authority' while the certificates are valid.
connectorOf :: Network -> IO Connector
connectorOf network = newConnector network authority (pure issued) eselsohr (pure ())

------------------------------------------------------------------------
-- State of a test
------------------------------------------------------------------------

openDescriptors :: IO Int
openDescriptors = length <$> listDirectory "/dev/fd"

waitUntil :: IO Bool -> IO ()
waitUntil condition = condition >>= \met -> unless met (threadDelay 1000 >> waitUntil condition)

-- | An action that adds a value, and one that returns all values so far in their order.
collecting :: IO (a -> IO (), IO [a])
collecting = do
    values <- newIORef []
    pure (\value -> atomicModifyIORef' values (\earlier -> (value : earlier, ())), reverse <$> readIORef values)

-- | Wait without an end.
lasting :: IO a
lasting = forever (threadDelay 1000000)
