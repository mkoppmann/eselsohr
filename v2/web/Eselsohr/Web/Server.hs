{- |
Module      : Eselsohr.Web.Server
Description : The bridge to Warp, response headers, and Warp settings

'application' answers each request with 'answer' for a public origin, the collections of a host, an operator-message sink, and a handler that finds the titles of web pages, if there is one.
This is the only place where a request meets unrestricted IO: each request starts a computation of its own, which receives the collections, a stream for operator messages, the capability to find titles, and the action that reads its body, and so shares no capability with another request, and no state except what the handler counts to limit the fetches of all.

Every response carries 'securityHeaders'.
They disable caching, send no referrer, disable content-type sniffing, ask crawlers not to index or follow the page, and set a content security policy.
The policy allows no resources by default, so pages load no scripts, images, or frames, and no styles except the embedded stylesheet, which 'styleSource' names by its digest.
It also forbids a base URL, allows form submissions only to the same origin, and forbids framing the page, because @default-src@ does not cover these three directives.
The same headers close the connection after each response.
A reverse proxy could otherwise send the requests of several holders over one connection, and the end of one request could be taken for the start of the next one.
Warp then waits up to two seconds for the other side to close too, because closing while a rejected body still arrives resets the connection, and the response can get lost.

'serve' runs 'application' with 'serverSettings' for a configuration, the collections of a host, and the same handler, and reports the listener and public origin to the operator once the server listens.
The listener is a port, which Warp opens, or a socket of "Eselsohr.Web.UnixSocket".
'serverSettings' configures Warp for an operator-message sink, but not the listener.
Warp answers malformed requests and uncaught exceptions itself, outside the application, so its exception-response hook renders the error pages with the same headers.
Its exception hook writes only a fixed message with the exception's type, never the exception's text or the request, and skips the exceptions that Warp's default hook skips, such as malformed requests and closed connections.
HTTP/2 is disabled, because the reverse proxy doesn’t need it, and its threads have let exceptions escape both hooks, whose text GHC then printed.

'writeMessage' turns a handle into an operator-message sink that keeps messages of parallel requests apart.
It writes each message at once, while @Text.hPutStrLn@ can write the characters one by one to an unbuffered handle such as standard error.

> serve config host Nothing (writeMessage stderr)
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
import Control.Exception (SomeAsyncException, SomeException (..), fromException, throw)
import Control.Monad (when)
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
import Eselsohr.Web.UnixSocket (withUnixSocket)
import Network.HTTP.Types
import Network.Wai
import Network.Wai.Handler.Warp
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

-- | Add the security headers to every response, replacing headers of the same names.
withSecurityHeaders :: Middleware
withSecurityHeaders app request respond = app request (respond . addSecurityHeaders)

addSecurityHeaders :: Response -> Response
addSecurityHeaders = mapResponseHeaders $ \headers ->
    securityHeaders <> filter ((`notElem` map fst securityHeaders) . fst) headers

------------------------------------------------------------------------
-- Running the server
------------------------------------------------------------------------

-- | Serve until the process ends; failing to resolve or open the listener throws an 'IOError'.
serve :: Config -> CollectionHost -> (forall e. Maybe (IOE e -> PublicWeb e)) -> (Text -> IO ()) -> IO ()
serve config host web logMessage = case configListener config of
    PortListener name port -> runSettings (setHost (fromString (Text.unpack name)) . setPort port . announcing $ portAddress name port) served
    SocketListener path -> withUnixSocket path $ \listener -> runSettingsSocket (announcing (Text.pack path)) listener served
  where
    served = application (configPublicOrigin config) logMessage web host
    announcing address = setBeforeMainLoop (logMessage (started address)) (serverSettings logMessage)
    started address = "Eselsohr listens on " <> address <> " for " <> renderPublicOrigin (configPublicOrigin config) <> "."
    portAddress name port
        | Text.any (== ':') name = "[" <> name <> "]:" <> Text.pack (show port)
        | otherwise = name <> ":" <> Text.pack (show port)

serverSettings :: (Text -> IO ()) -> Settings
serverSettings logMessage =
    setHTTP2Disabled
        . setGracefulCloseTimeout1 2000
        . setOnException (const (logException logMessage))
        . setOnExceptionResponse exceptionResponse
        $ defaultSettings

-- | Report the exception's type only, because its text could contain request data.
logException :: (Text -> IO ()) -> SomeException -> IO ()
logException logMessage exception@(SomeException inner) =
    when (defaultShouldDisplayException exception) $
        logMessage ("A request failed with an exception of type " <> Text.pack (show (typeOf inner)) <> ".")

-- | The error page for an exception that Warp caught, with the security headers.
exceptionResponse :: SomeException -> Response
exceptionResponse exception
    | Just (_ :: SomeAsyncException) <- fromException exception = throw exception
    | otherwise = addSecurityHeaders $ case fromException exception of
        Just PayloadTooLarge -> pageResponse status413 BodyTooLargePage
        Just RequestHeaderFieldsTooLarge -> pageResponse status431 BadRequestPage
        Just _ -> pageResponse status400 BadRequestPage
        Nothing -> pageResponse status500 ServerErrorPage

-- | Write a message and its line break as UTF-8 at once.
writeMessage :: Handle -> Text -> IO ()
writeMessage handle message = ByteString.hPutStr handle (encodeUtf8 (message <> "\n"))
