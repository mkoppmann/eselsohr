{- |
Module      : Eselsohr.Fetch.Connect
Description : Connections to public websites

The resolver is asked once for the host, and only addresses that "Eselsohr.Fetch.Address" accepted for this answer are connected to, so a second answer of the name server can’t redirect the connection.
An answer with more than 32 addresses is refused, because each one costs a check and possibly an attempt to connect.
The accepted addresses are tried in their order, each except the last for a second, because a server with a broken IPv6 network should still reach a site that also has an IPv4 address.
Before that, the addresses of the server itself are determined, among them those of the host that the visit names as the one of Eselsohr, and if this fails, nothing is connected.

The server certificate has to belong to the host in the URL, be valid at the time of the given clock, and lead to one of the given authorities.
A host that is an address, in whatever notation, needs a certificate for this address, and its connection sends no server name.

The bytes that a connection receives are limited and counted at the socket, because the libraries also receive bytes that they don’t return, such as the headers of TLS records.

Every wait can be cancelled, which is how a time limit ends it.
A lookup is a foreign call that nothing interrupts, so it continues in a thread of its own, and only the wait for it ends.
A t'Connector' runs at most eight of these threads, so unresponsive name servers can’t occupy more of them, and 'withFreePlace' at most eight fetches, because each one takes a connection and memory.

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

data Connector = Connector
    { network :: Network
    , authorities :: CertificateStore
    , clock :: IO UTCTime
    , reportUnknownOrigin :: IO ()
    -- ^ Only its first use has an effect.
    , runningLookups :: IORef Int
    , runningFetches :: IORef Int
    , originAddresses :: IORef [Address]
    -- ^ Every address that the public origin had so far, because the resolver doesn’t tell if it only got a part of them.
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

-- | The host of Eselsohr is resolved for each connection, because its address can change while the server runs.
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
Their number only decreases when the resolver returns, not when the caller stops waiting.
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

-- | Run a fetch, or return 'Nothing' at once if eight others are running.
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

-- | The last address has no limit of its own, because no other one is left to try.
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
