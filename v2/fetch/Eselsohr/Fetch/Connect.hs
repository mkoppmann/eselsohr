{- |
Module      : Eselsohr.Fetch.Connect
Description : Connections to public websites

'withConnection' opens a connection to the website of a t'Visit', passes it to a function, and closes it afterward, also if the function fails or is cancelled.
It connects with TLS if the URL of the visit starts with @https@.

It asks the resolver once for the host and connects only to addresses that "Eselsohr.Fetch.Address" accepted for this answer, so a second answer of the name server can’t redirect it.
An answer with more than 32 addresses is refused, because each one costs a check and possibly an attempt to connect.
The accepted addresses are tried in their order until one accepts the connection.
If this takes longer than a second, the next one follows, because a server with a broken IPv6 network should still reach a site that offers both.
Before that, the addresses of the server itself are determined, among them those of the host that the visit names as the one of Eselsohr.
If this fails, nothing is connected.
A t'Connector' remembers each address that the host of Eselsohr had, because the resolver doesn’t tell if it only got a part of them.

The server certificate has to belong to the host in the URL, be valid at the time of the given clock, and lead to one of the given authorities.
A host that is an address, in whatever notation, needs a certificate for this address, and its connection sends no server name.

A connection receives a limited number of bytes, which its user can change.
They are counted at the socket, because the libraries also receive bytes that they don’t return, such as the headers of TLS records.

Every wait can be cancelled, which is how a time limit ends it.
A lookup is the exception, because it is a foreign call that nothing interrupts: it continues in a thread of its own, and only the wait for it ends.
A t'Connector' counts these threads and starts at most eight, so unresponsive name servers can’t occupy more of them.
It also counts the fetches of its user, which can consist of several connections: 'withFreePlace' runs at most eight of them at once, because each one takes a connection and memory.

A t'ConnectFailure' contains neither the URL nor an error message, because both could contain secrets.
The function that uses the connection handles its own errors, which 'connectionError' recognizes.

> connector <- newConnector systemNetwork authorities getCurrentTime (pure ())
> withConnection connector 65536 visit (\connection _ -> connectionRead connection)
-}
module Eselsohr.Fetch.Connect
    ( Connector
    , newConnector
    , withConnection
    , ConnectFailure (..)

      -- * For users of a connection
    , connectionError

      -- * Places
    , withFreePlace
    ) where

import Control.Applicative ((<|>))
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, SomeException, bracket, evaluate, fromException, mask_, onException, throwIO, try, tryJust)
import Control.Monad (join, unless, void, when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Char (isDigit, isHexDigit)
import Data.Foldable (traverse_)
import Data.Hourglass (Elapsed (..), Seconds (..), timeFromElapsed)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (intercalate, uncons, union)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.X509.CertificateStore (CertificateStore, listCertificates)
import Data.X509.Validation (defaultChecks, defaultHooks, validatePure)
import Eselsohr.Fetch.Address (Address (..), AnswerRefusal, PublicAddress, ServerAddresses (ServerAddresses), checkAnswer, publicAddress)
import Eselsohr.Fetch.Network (Network (..))
import Eselsohr.Fetch.Visit (Visit, visitOwnHost, visitUrl)
import Eselsohr.WebUrl (renderWebUrl, urlHost)
import Network.HTTP.Client.Internal (Connection (..), unHttpExceptionContentWrapper)
import Network.Socket (PortNumber, Socket, close)
import Network.Socket.ByteString (recv, sendAll)
import Network.TLS qualified as TLS
import Numeric (showHex)
import System.Timeout (timeout)

-- | What connecting needs from the host, and the numbers of lookups and fetches that are running.
data Connector = Connector
    { network :: Network
    , authorities :: CertificateStore
    , clock :: IO UTCTime
    , reportUnknownOrigin :: IO ()
    -- ^ Only its first use has an effect.
    , runningLookups :: IORef Int
    , runningFetches :: IORef Int
    , originAddresses :: IORef [Address]
    -- ^ Every address that the public origin had so far.
    }

{- | Make a connector that every fetch uses, so that its limits apply to all of them together.

This evaluates the certificates of the authorities completely.
@crypton-x509@ would otherwise do it during a handshake, and if this one is cancelled, it stores the cancellation in place of the certificates, so every later connection would fail.

The last argument runs the first time that the host of Eselsohr can’t be resolved.
-}
newConnector :: Network -> CertificateStore -> IO UTCTime -> IO () -> IO Connector
newConnector access trusted now report = do
    void (evaluate (length (show (listCertificates trusted))))
    reported <- newIORef False
    -- In a thread of its own, a report that fails or waits holds up neither the lookup nor the fetch.
    let reportOnce = atomicModifyIORef' reported (True,) >>= (`unless` void (forkIO report))
    Connector access trusted now reportOnce <$> newIORef 0 <*> newIORef 0 <*> newIORef []

data ConnectFailure
    = -- | Eight lookups are already running.
      TooManyLookups
    | -- | The lookup of the host failed.
      UnknownHost
    | -- | The addresses of the server that connects couldn’t be determined.
      UnknownServer
    | -- | The host has more than 32 addresses.
      TooManyAddresses
    | -- | At least one address of the host may not be used.
      Refused AnswerRefusal
    | -- | No address accepted the connection.
      Unreachable
    | -- | The TLS handshake failed, for example because of the certificate.
      Untrusted
    deriving stock (Eq, Show)

{- | Pass a connection that receives at most this many bytes to a function, together with an action that replaces the number of bytes that are left.

The chunk that reaches the limit can exceed it, and receiving another one fails.
-}
withConnection :: Connector -> Int -> Visit -> (Connection -> (Int -> IO ()) -> IO a) -> IO (Either ConnectFailure a)
withConnection connector allowed visit use = do
    located <- locate connector visit
    case located of
        Left failure -> pure (Left failure)
        Right addresses ->
            bracket (openFirst (network connector) port addresses) (traverse_ (close . snd)) $ \case
                Nothing -> pure (Left Unreachable)
                Just (address, opened) -> do
                    left <- newIORef allowed
                    connected <-
                        if encrypted
                            then startTls connector (peerName host address) left opened
                            else Right <$> newConnection (counted left ByteString.length (recv opened 8192)) (sendAll opened)
                    either (pure . Left) (\connection -> Right <$> use connection (writeIORef left)) connected
  where
    host = urlHost (visitUrl visit)
    encrypted = "https:" `Text.isPrefixOf` renderWebUrl (visitUrl visit)
    port = if encrypted then 443 else 80

------------------------------------------------------------------------
-- Addresses
------------------------------------------------------------------------

-- | The addresses of the host if all of them may be used.
locate :: Connector -> Visit -> IO (Either ConnectFailure (NonEmpty PublicAddress))
locate connector visit = do
    answer <- runLookup connector (resolveHost (network connector) (urlHost (visitUrl visit)))
    -- Most refused addresses are refused for every server, so the questions about this one can wait.
    case answer >>= \found -> found <$ (few found >> check (ServerAddresses [] []) found) of
        Left failure -> pure (Left failure)
        Right found -> do
            server <- serverAddresses connector visit found
            pure (server >>= \known -> check known found)
  where
    few found = if null (drop 32 found) then Right () else Left TooManyAddresses
    check server = first Refused . checkAnswer server

serverAddresses :: Connector -> Visit -> [Address] -> IO (Either ConnectFailure ServerAddresses)
serverAddresses connector visit destinations = do
    -- A resolver can take longer to fail than the fetch waits, so the lookup reports this itself.
    origin <- runLookup connector (resolveHost (network connector) (visitOwnHost visit) `onException` reportUnknownOrigin connector)
    case origin of
        Left _ -> pure (Left UnknownServer)
        Right [] -> pure (Left UnknownServer)
        Right now -> do
            originFound <- atomicModifyIORef' (originAddresses connector) (\earlier -> let known = now `union` earlier in (known, known))
            interfaces <- try @IOException (traverse (serverAddressesFor (network connector)) destinations)
            pure $ case interfaces of
                Left _ -> Left UnknownServer
                Right found -> Right (ServerAddresses (concat found) originFound)

{- | Run a lookup in a thread of its own, unless too many of them are running.

The number of running lookups only decreases when the resolver returns, not when the caller stops waiting.
The mask keeps a cancellation from separating the number from its thread, and still lets it end the wait.
-}
runLookup :: Connector -> IO [Address] -> IO (Either ConnectFailure [Address])
runLookup connector resolve = mask_ $ do
    free <- takePlace (runningLookups connector)
    if not free
        then pure (Left TooManyLookups)
        else do
            result <- newEmptyMVar
            void (forkIO (try resolve <* finished >>= putMVar result)) `onException` finished
            answer <- takeMVar result
            case answer of
                Right addresses -> pure (Right addresses)
                Left err
                    | isJust (fromException @IOException err) -> pure (Left UnknownHost)
                    | otherwise -> throwIO @SomeException err
  where
    finished = leavePlace (runningLookups connector)

------------------------------------------------------------------------
-- Places
------------------------------------------------------------------------

{- | Run a fetch, or return 'Nothing' at once if eight others are running.

Its place is free again when it ends in any way.
-}
withFreePlace :: Connector -> IO a -> IO (Maybe a)
withFreePlace connector fetch = bracket (takePlace places) (`when` leavePlace places) $ \free ->
    if free then Just <$> fetch else pure Nothing
  where
    places = runningFetches connector

-- | Take one of eight places, unless all of them are taken.
takePlace :: IORef Int -> IO Bool
takePlace places = atomicModifyIORef' places $ \taken -> if taken < 8 then (taken + 1, True) else (taken, False)

leavePlace :: IORef Int -> IO ()
leavePlace places = atomicModifyIORef' places (\taken -> (taken - 1, ()))

------------------------------------------------------------------------
-- TCP
------------------------------------------------------------------------

-- | Connect to the first address that accepts it, and give each one except the last a second.
openFirst :: Network -> PortNumber -> NonEmpty PublicAddress -> IO (Maybe (PublicAddress, Socket))
openFirst access port (address :| others) = case nonEmpty others of
    Nothing -> attempt
    Just next -> timeout 1000000 attempt >>= maybe (openFirst access port next) (pure . Just) . join
  where
    attempt = either (const Nothing) (Just . (address,)) <$> try @IOException (openConnection access address port)

-- | Receive something with this number of bytes unless none are left.
counted :: IORef Int -> (received -> Int) -> IO received -> IO received
counted left size receive = do
    before <- readIORef left
    when (before <= 0) (throwIO (userError "too many bytes"))
    received <- receive
    received <$ modifyIORef' left (subtract (size received))

{- | A connection that receives and sends chunks with the given actions, and that 'withConnection' closes.

The functions of @http-client@ for this add a finalizer, which can close the connection while its last chunk is still awaited.
-}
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

-- | What the certificate of a website has to be valid for.
data PeerName = Named Text | Literal Address

{- | The name of a host without the dot at its end, or its address if the host is one in any notation.

The resolver reads a host as an IPv4 address only if its last part is a number, which the last part of a name never is.
-}
peerName :: Text -> PublicAddress -> PeerName
peerName host address
    | Text.isPrefixOf "[" name || Text.all isDigit end || maybe False (Text.all isHexDigit) (Text.stripPrefix "0x" end) = Literal (publicAddress address)
    | otherwise = Named name
  where
    name = fromMaybe host (Text.stripSuffix "." host)
    end = snd (Text.breakOnEnd "." name)

-- | A socket that receives at most the number of bytes that are left.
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

-- | Recognize the errors of a connection, which the other side can cause.
connectionError :: SomeException -> Maybe ()
connectionError err =
    void (fromException @IOException err)
        <|> void (fromException @TLS.TLSException err)
        <|> void (unHttpExceptionContentWrapper <$> fromException err)

{- | The defaults of the library except for what it would take from the host itself.

It would write the keys of each connection to the file that the variable @SSLKEYLOGFILE@ names, and check certificates with the clock of the system.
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
