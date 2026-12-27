{- |
Module      : Eselsohr.Fetch.Connect
Description : Connections to public websites

The resolver is asked once for the host, and only addresses that "Eselsohr.Fetch.Address" accepted for this answer are connected to, so a second answer of the name server can’t redirect the connection.
Before that, the addresses of the server itself are determined, among them those of the host of Eselsohr, and if this fails, nothing is connected.

Every wait can be cancelled, which is how a time limit ends it.
A t'Connector' limits how many lookups and fetches run at once.

A t'ConnectFailure' contains neither the URL nor an error message, because both could contain secrets.
The function that uses the connection handles its own errors, which 'connectionError' recognizes.

> connector <- newConnector systemNetwork authorities getCurrentTime own (pure ())
> left <- newIORef 65536
> withConnection connector left visit connectionRead
-}
module Eselsohr.Fetch.Connect
    ( Connector
    , newConnector
    , ownHost
    , withConnection
    , ConnectFailure (..)

      -- * For users of a connection
    , connectionError

      -- * Places
    , withFreePlace
    ) where

import Control.Applicative ((<|>))
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, SomeException, bracket, evaluate, finally, fromException, mask_, onException, throwIO, try, tryJust)
import Control.Monad (join, unless, void, when)
import Data.Bifunctor (bimap, first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Char (isDigit, isHexDigit)
import Data.Foldable (toList, traverse_)
import Data.Hourglass (Elapsed (..), Seconds (..), timeFromElapsed)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (intercalate, uncons)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.X509.CertificateStore (CertificateStore, listCertificates)
import Data.X509.Validation (defaultChecks, defaultHooks, validatePure)
import Eselsohr.Fetch.Address (Address (..), PublicAddress, ServerAddresses (..), checkAnswer, publicAddress)
import Eselsohr.Fetch.Network (Network (..))
import Eselsohr.Fetch.Visit (OwnHost, Visit, renderOwnHost, visitUrl)
import Eselsohr.WebUrl (WebUrl, hostName, isHttps, urlHost)
import Network.HTTP.Client.Internal (Connection (..), unHttpExceptionContentWrapper)
import Network.Socket (PortNumber, Socket, close)
import Network.Socket.ByteString (recv, sendAll)
import Network.TLS qualified as TLS
import Numeric (showHex)
import System.Timeout (timeout)

data Connector = Connector
    { network :: Network
    , authorities :: CertificateStore
    , clock :: IO UTCTime
    , origin :: OwnHost
    , knownAddresses :: IORef (Set Address)
    -- ^ Every address that this host had so far, because the resolver doesn’t tell if it only got a part of them.
    , reportUnknownOrigin :: IO ()
    -- ^ Only its first use has an effect.
    , runningLookups :: IORef Int
    , runningFetches :: IORef Int
    }

{- | Make a connector that every fetch uses, so that its limits apply to all of them together.

This evaluates the certificates of the authorities completely.
@crypton-x509@ would otherwise do it during a handshake, and if this one is cancelled, it stores the cancellation in place of the certificates, so every later connection would fail.

The last argument runs the first time that the host of Eselsohr can’t be resolved.
-}
newConnector :: Network -> CertificateStore -> IO UTCTime -> OwnHost -> IO () -> IO Connector
newConnector access trusted now own report = do
    void (evaluate (length (show (listCertificates trusted))))
    known <- newIORef Set.empty
    reported <- newIORef False
    lookups <- newIORef 0
    fetches <- newIORef 0
    pure
        Connector
            { network = access
            , authorities = trusted
            , clock = now
            , origin = own
            , knownAddresses = known
            , -- In a thread of its own, a report that fails or waits holds up neither the lookup nor the fetch.
              reportUnknownOrigin = atomicModifyIORef' reported (True,) >>= (`unless` void (forkIO report))
            , runningLookups = lookups
            , runningFetches = fetches
            }

-- | The host of Eselsohr itself, whose addresses are refused.
ownHost :: Connector -> OwnHost
ownHost = origin

data ConnectFailure
    = -- | Eight lookups are already running.
      TooManyLookups
    | -- | The lookup of the host failed.
      UnknownHost
    | -- | The addresses of the server that connects couldn’t be determined.
      UnknownServer
    | -- | The host has more than 32 addresses.
      TooManyAddresses
    | -- | At least one address of the host isn’t public or belongs to the server or its network.
      NotPublic
    | -- | No address accepted the connection.
      Unreachable
    | -- | The TLS handshake failed, for example because of the certificate.
      Untrusted
    deriving stock (Eq, Show)

{- | Pass a connection to a function, which must not keep it.

The number in the reference says how many bytes may still arrive, and the function can change it.
The chunk that reaches this limit can exceed it, and receiving another one fails.
The bytes are counted at the socket, because the libraries also receive bytes that they don’t return, such as the headers of TLS records.
-}
withConnection :: Connector -> IORef Int -> Visit -> (Connection -> IO a) -> IO (Either ConnectFailure a)
withConnection connector left visit use = do
    located <- locate connector url
    case located of
        Left failure -> pure (Left failure)
        Right addresses ->
            bracket (openFirst (network connector) port addresses) (traverse_ (close . snd)) $ \case
                Nothing -> pure (Left Unreachable)
                Just (address, opened) -> do
                    connected <-
                        if isHttps url
                            then startTls connector (peerName (hostName url) address) left opened
                            else Right <$> newConnection (counted left ByteString.length (recv opened 8192)) (sendAll opened)
                    traverse use connected
  where
    url = visitUrl visit
    port = if isHttps url then 443 else 80

------------------------------------------------------------------------
-- Addresses
------------------------------------------------------------------------

-- | An answer with more than 32 addresses is refused, because each one costs a check and possibly an attempt to connect.
locate :: Connector -> WebUrl -> IO (Either ConnectFailure (NonEmpty PublicAddress))
locate connector url = do
    answer <- runLookup connector (resolveHost (network connector) (urlHost url))
    case answer of
        Left failure -> pure (Left failure)
        Right found
            | length found > 32 -> pure (Left TooManyAddresses)
            -- Most refused addresses are refused for every server, so the questions about this one can wait.
            | isNothing (checkAnswer (ServerAddresses [] []) found) -> pure (Left NotPublic)
            | otherwise -> do
                server <- serverAddresses connector found
                pure (server >>= \known -> maybe (Left NotPublic) Right (checkAnswer known found))

-- | The host of Eselsohr is resolved for each connection, because its address can change while the server runs.
serverAddresses :: Connector -> NonEmpty Address -> IO (Either ConnectFailure ServerAddresses)
serverAddresses connector destinations = do
    -- A resolver can take longer to fail than the fetch waits, so the lookup reports this itself.
    resolved <- runLookup connector (resolveHost (network connector) (renderOwnHost (origin connector)) `onException` reportUnknownOrigin connector)
    case resolved of
        Left _ -> pure (Left UnknownServer)
        Right now -> do
            origins <- atomicModifyIORef' (knownAddresses connector) (\earlier -> let known = foldr Set.insert earlier now in (known, known))
            interfaces <- try @IOException (traverse (serverAddressesFor (network connector)) destinations)
            pure (bimap (const UnknownServer) (\found -> ServerAddresses{interfaceAddresses = concat found, originAddresses = toList origins}) interfaces)

{- | Run a lookup in a thread of its own, unless eight of them are running.

A lookup is a foreign call that nothing interrupts, so it continues when the caller stops waiting, and its place only becomes free when the resolver returns.
Unresponsive name servers can therefore occupy no more than eight threads.
The mask keeps a cancellation from separating the place from its thread, and still lets it end the wait.
-}
runLookup :: Connector -> IO (NonEmpty Address) -> IO (Either ConnectFailure (NonEmpty Address))
runLookup connector resolve = mask_ $ do
    free <- takePlace places
    if not free
        then pure (Left TooManyLookups)
        else do
            result <- newEmptyMVar
            void . forkIO $ (try @SomeException resolve `finally` leavePlace places) >>= putMVar result
            first (const UnknownHost) <$> takeMVar result
  where
    places = runningLookups connector

------------------------------------------------------------------------
-- Places
------------------------------------------------------------------------

-- | Run a fetch, or return 'Nothing' at once if eight others are running, because each one takes a connection and memory.
withFreePlace :: Connector -> IO a -> IO (Maybe a)
withFreePlace connector fetch = bracket (takePlace places) (`when` leavePlace places) $ \free ->
    if free then Just <$> fetch else pure Nothing
  where
    places = runningFetches connector

takePlace :: IORef Int -> IO Bool
takePlace places = atomicModifyIORef' places $ \taken -> if taken < 8 then (taken + 1, True) else (taken, False)

leavePlace :: IORef Int -> IO ()
leavePlace places = atomicModifyIORef' places (\taken -> (taken - 1, ()))

------------------------------------------------------------------------
-- TCP
------------------------------------------------------------------------

{- | Try the addresses in their order, each except the last for a second, because a server with a broken IPv6 network should still reach a site that also has an IPv4 address.
The caller has to mask this, or a cancellation could lose a socket that has just been connected.
-}
openFirst :: Network -> PortNumber -> NonEmpty PublicAddress -> IO (Maybe (PublicAddress, Socket))
openFirst access port (address :| others) = case nonEmpty others of
    Nothing -> attempt
    Just next -> timeout 1000000 attempt >>= maybe (openFirst access port next) (pure . Just) . join
  where
    attempt = either (const Nothing) (Just . (address,)) <$> try @IOException (openConnection access address port)

counted :: IORef Int -> (received -> Int) -> IO received -> IO received
counted left size receive = do
    before <- readIORef left
    when (before <= 0) (throwIO (userError "too many bytes"))
    received <- receive
    received <$ modifyIORef' left (subtract (size received))

-- | Only 'withConnection' closes it, because the functions of @http-client@ add a finalizer, which can close a connection while its last chunk is still awaited.
newConnection :: IO ByteString -> (ByteString -> IO ()) -> IO Connection
newConnection receive send = do
    returned <- newIORef []
    pure
        Connection
            { connectionRead =
                atomicModifyIORef' returned (maybe ([], Nothing) (\(chunk, rest) -> (rest, Just chunk)) . uncons) >>= maybe receive pure
            , connectionUnread = \chunk -> atomicModifyIORef' returned (\rest -> (chunk : rest, ()))
            , connectionWrite = send
            , connectionClose = pure ()
            }

------------------------------------------------------------------------
-- TLS
------------------------------------------------------------------------

data PeerName = Named Text | Literal Address

{- | The address if the host is one in any notation, and otherwise the name, which has to come without the dot at its end.
The resolver reads a host as an IPv4 address only if its last part is a number, which the last part of a name never is.
-}
peerName :: Text -> PublicAddress -> PeerName
peerName host address
    | "[" `Text.isPrefixOf` host || Text.all isDigit end || any (Text.all isHexDigit) (Text.stripPrefix "0x" end) = Literal (publicAddress address)
    | otherwise = Named host
  where
    end = snd (Text.breakOnEnd "." host)

data Limited = Limited (IORef Int) Socket

instance TLS.HasBackend Limited where
    initializeBackend (Limited _ opened) = TLS.initializeBackend opened
    getBackend (Limited left opened) = plain{TLS.backendRecv = counted left ByteString.length . TLS.backendRecv plain}
      where
        plain = TLS.getBackend opened

    -- Without this, the library receives in a thread of its own if the website has asked for a certificate, and no limit of the fetch applies to its memory.
    getBackendRecvWith (Limited left opened) = do
        TLS.RecvWith receive <- TLS.getBackendRecvWith opened
        pure (TLS.RecvWith (\size stop -> counted left (either (const 0) ByteString.length) (receive size stop)))

startTls :: Connector -> PeerName -> IORef Int -> Socket -> IO (Either ConnectFailure Connection)
startTls connector peer left opened = do
    context <- TLS.contextNew (Limited left opened) (tlsParameters connector peer)
    shaken <- tryJust connectionError (TLS.handshake context)
    case shaken of
        Left () -> pure (Left Untrusted)
        Right () -> Right <$> newConnection (TLS.recvData context) (TLS.sendData context . Lazy.fromStrict)

connectionError :: SomeException -> Maybe ()
connectionError err =
    void (fromException @IOException err)
        <|> void (fromException @TLS.TLSException err)
        -- This function is the only name that @http-client@ exports for the type of its own errors.
        <|> void (unHttpExceptionContentWrapper <$> fromException err)

{- | The certificate has to belong to the host in the URL, be valid at the time of the clock, and lead to one of the authorities.
A host that is an address needs a certificate for this address, and its connection sends no server name.

Everything else is the default of the library, except for what it would take from the machine that it runs on.
The library would write the keys of each connection to the file that the variable @SSLKEYLOGFILE@ names, and check certificates with the clock of the system.
-}
tlsParameters :: Connector -> PeerName -> TLS.ClientParams
tlsParameters connector peer =
    (TLS.defaultParamsClient name "")
        { TLS.clientUseServerNameIndication = named
        , -- A ticket would only be useful for another connection.
          TLS.clientWantTicket = False
        , TLS.clientShared = TLS.defaultShared{TLS.sharedCAStore = authorities connector}
        , TLS.clientHooks = TLS.defaultClientHooks{TLS.onServerCertificate = checkCertificate}
        , TLS.clientDebug = TLS.defaultDebugParams{TLS.debugKeyLogger = const (pure ())}
        }
  where
    (named, name) = case peer of
        Named host -> (True, Text.unpack host)
        Literal address -> (False, renderAddress address)
    checkCertificate trusted _ service chain = do
        now <- clock connector
        let time = timeFromElapsed (Elapsed (Seconds (floor (utcTimeToPOSIXSeconds now))))
        pure (validatePure time defaultHooks defaultChecks trusted service chain)

renderAddress :: Address -> String
renderAddress = \case
    IPv4 a b c d -> intercalate "." (map show [a, b, c, d])
    IPv6 a b c d e f g h -> intercalate ":" (map (`showHex` "") [a, b, c, d, e, f, g, h])
