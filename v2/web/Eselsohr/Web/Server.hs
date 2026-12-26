{- |
Module      : Eselsohr.Web.Server
Description : The bridge to Warp, response headers, and Warp settings

'application' is the only place where a request meets unrestricted IO.
Each request starts a computation of its own, which receives the collections, a stream for operator messages, the capability to find titles, and the action that reads its body.
So it shares no capability with another request, and no state except the turns of the collections and what limits the fetches of all.

Every response carries 'securityHeaders'.
The policy allows no resources except the embedded stylesheet, and it covers base URLs, forms, and framing separately, because @default-src@ doesn’t.
The connection closes after each response, because a reverse proxy could otherwise send the requests of several holders over one, and the end of one request could be taken for the start of the next one.
Warp then waits up to two seconds for the other side to close too, because closing while a rejected body still arrives resets the connection, and the response can get lost.

'serve' handles at most 200 connections at once, and further ones wait in the queue of the operating system.
Once the given wait has ended, it accepts no more connections and closes those without a running request.
The other requests have six seconds to end and are then cancelled, and 'serve' returns once their transactions are rolled back and their databases closed.

Warp answers malformed requests and uncaught exceptions outside of the application, so 'serverSettings' gives it the same error pages and headers.
Of an exception, the operator only learns the type, because its text could contain request data.
HTTP/2 is disabled, because the reverse proxy doesn’t need it, and its threads have let exceptions escape both hooks of Warp, whose text GHC then printed.

> serve lookupEnv config host Nothing (writeMessage stderr) (readMVar stopped)
-}
module Eselsohr.Web.Server
    ( -- * Application
      application

      -- * Response headers
    , securityHeaders

      -- * Running the server
    , serve
    , serverSettings
    , writeMessage
    ) where

import Bluefin.Capability.Yield (forEach)
import Bluefin.IO (IOE, effIO, runEff)
import Control.Concurrent (forkIO, forkIOWithUnmask, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (SomeAsyncException, SomeException (..), bracket, fromException, throw, throwIO, try)
import Control.Monad (unless, void, when)
import Data.ByteString qualified as ByteString
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Typeable (typeOf)
import Eselsohr.Config (Config (..), Listener (..), PublicOrigin, renderPublicOrigin)
import Eselsohr.Fetch (PublicWeb)
import Eselsohr.Store.Runtime (CollectionHost, withHost)
import Eselsohr.Web.Answer (answer, pageResponse)
import Eselsohr.Web.Html (Page (..))
import Eselsohr.Web.Style (styleSource)
import Eselsohr.Web.SystemdSocket (systemdSocket)
import Eselsohr.Web.UnixSocket (withUnixSocket)
import GHC.Conc (STM, atomically, newTVarIO, readTVar, readTVarIO, retry, throwSTM, writeTVar)
import Network.HTTP.Types
import Network.Wai
import Network.Wai.Handler.Warp
import Network.Wai.Handler.Warp.Internal (AcceptStopped (..), settingsAccept)
import System.IO (Handle)

------------------------------------------------------------------------
-- Application
------------------------------------------------------------------------

application :: PublicOrigin -> (Text -> IO ()) -> (forall e. Maybe (IOE e -> PublicWeb e)) -> CollectionHost -> Application
application origin logMessage web host = withSecurityHeaders $ \request respond -> do
    response <- runEff $ \io ->
        withHost io host $ \collections ->
            forEach
                (\messages -> answer origin collections messages (fmap ($ io) web) (effIO io (getRequestBodyChunk request)) request)
                (effIO io . logMessage)
    respond response

------------------------------------------------------------------------
-- Response headers
------------------------------------------------------------------------

securityHeaders :: ResponseHeaders
securityHeaders =
    [ ("Cache-Control", "no-store")
    , ("Referrer-Policy", "no-referrer")
    , ("X-Content-Type-Options", "nosniff")
    , ("X-Robots-Tag", "noindex, nofollow")
    , ("Content-Security-Policy", "default-src 'none'; style-src " <> styleSource <> "; base-uri 'none'; form-action 'self'; frame-ancestors 'none'")
    , ("Connection", "close")
    ]

withSecurityHeaders :: Middleware
withSecurityHeaders app request respond = app request (respond . addSecurityHeaders)

addSecurityHeaders :: Response -> Response
addSecurityHeaders = mapResponseHeaders $ \headers ->
    securityHeaders <> filter ((`notElem` map fst securityHeaders) . fst) headers

------------------------------------------------------------------------
-- Running the server
------------------------------------------------------------------------

-- | Serve until the wait has ended; failing to resolve or open the listener, or to accept connections, throws an 'IOError'.
serve :: (String -> IO (Maybe String)) -> Config -> CollectionHost -> (forall e. Maybe (IOE e -> PublicWeb e)) -> (Text -> IO ()) -> IO () -> IO ()
serve variable config host web logMessage awaitStop = do
    (state, settings) <- makeSettingsAndServerState
    let listening address = runUntil awaitStop state (setBeforeMainLoop (logMessage (started address)) (serverSettings logMessage settings))
    case configListener config of
        PortListener name port -> listening (portAddress name port) $ \settings' -> runSettings (setHost (fromString (Text.unpack name)) (setPort port settings')) served
        SocketListener path -> listening (Text.pack path) $ \settings' -> withUnixSocket path $ \listener -> runSettingsSocket settings' listener served
        SystemdListener -> do
            (address, listener) <- systemdSocket variable
            listening (Text.pack (show address)) $ \settings' -> runSettingsSocket settings' listener served
  where
    served = application (configPublicOrigin config) logMessage web host
    started address = "Eselsohr listens on " <> address <> " for " <> renderPublicOrigin (configPublicOrigin config) <> "."
    portAddress name port
        | Text.any (== ':') name = "[" <> name <> "]:" <> Text.pack (show port)
        | otherwise = name <> ":" <> Text.pack (show port)

{- | Run Warp until the wait ends, and then until its connections have ended, which it cancels after six seconds.
The limit of Warp alone isn’t enough, because Warp notices no stop while it waits for a free descriptor, and doesn’t wait for the requests that it cancels.
If Warp can’t accept connections anymore, they have the same time, and this throws an 'IOError'.
-}
runUntil :: IO () -> ServerState -> Settings -> (Settings -> IO ()) -> IO ()
runUntil awaitStop state settings start = do
    ended <- newEmptyMVar
    stopping <- newTVarIO False
    let stopLater stop = void . forkIO $ do
            awaitStop
            atomically (writeTVar stopping True)
            stop
            threadDelay 6000000
            putMVar ended (Right ())
        limited = limitConnections (currentOpenConnectionsSTM state) (readTVar stopping) settings
        runWarp = start (setGracefulShutdownTimeout (Just 6) (setInstallShutdownHandler stopLater limited))

    bracket (forkIOWithUnmask (\unmask -> try @SomeException (unmask runWarp) >>= putMVar ended)) killThread $ \_ ->
        takeMVar ended >>= either throwIO pure

    atomically $ do
        open <- currentOpenConnectionsSTM state
        when (open > 0) retry

    stopped <- readTVarIO stopping
    unless stopped (ioError (userError "no more connections can be accepted"))

{- | Let Warp accept the next connection only once fewer than 200 are open.
A request uses up to three more descriptors for its collection, so the server stays below 1,024, also while it fetches titles.
Warp doesn’t interrupt this wait when the server stops, but expects this exception then.
-}
limitConnections :: STM Int -> STM Bool -> Settings -> Settings
limitConnections openConnections stopping settings = setAccept (\listener -> atomically awaitPlace >> settingsAccept settings listener) settings
  where
    awaitPlace = do
        stopped <- stopping
        when stopped (throwSTM AcceptStopped)
        open <- openConnections
        when (open >= 200) retry

serverSettings :: (Text -> IO ()) -> Settings -> Settings
serverSettings logMessage =
    setHTTP2Disabled
        . setTimeout 10
        . setSlowlorisSize maxBound -- Otherwise, each larger part of a request would start this time again.
        . setGracefulCloseTimeout1 2000
        . setOnException (const (logException logMessage))
        . setOnExceptionResponse exceptionResponse

logException :: (Text -> IO ()) -> SomeException -> IO ()
logException logMessage exception@(SomeException inner) =
    when (defaultShouldDisplayException exception) $
        logMessage ("A request failed with an exception of type " <> Text.pack (show (typeOf inner)) <> ".")

exceptionResponse :: SomeException -> Response
exceptionResponse exception
    | Just (_ :: SomeAsyncException) <- fromException exception = throw exception
    | otherwise = addSecurityHeaders $ case fromException exception of
        Just PayloadTooLarge -> pageResponse status413 BodyTooLargePage
        Just RequestHeaderFieldsTooLarge -> pageResponse status431 BadRequestPage
        Just _ -> pageResponse status400 BadRequestPage
        Nothing -> pageResponse status500 ServerErrorPage

-- | Write a message at once, since @Text.hPutStrLn@ can write single characters to an unbuffered handle and mix parallel messages.
writeMessage :: Handle -> Text -> IO ()
writeMessage handle message = ByteString.hPutStr handle (encodeUtf8 (message <> "\n"))
