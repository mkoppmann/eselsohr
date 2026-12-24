{- |
Module      : Eselsohr.Web.Server
Description : The WAI application, response headers, body limit, and Warp settings

'application' answers the routes of "Eselsohr.Web.Route" for a resolved collections directory and an operator-message sink.
It serves the deletion notice, the page of each bearer, and the submissions of the add and title forms.
Bearer routes pass the presented text to 'bindPresented', which rejects text that is not a well-formed bearer before any file is opened.
A bearer page runs 'showPage' with the grant and article readers bound to the presented bearer and renders it with "Eselsohr.Web.Page"; the @added@ query flag adds the fixed submission notice, and other query parameters are ignored.

Submissions are read and decoded with "Eselsohr.Web.Form" before any Store call; an undecodable body gives 400.

An addition runs 'submitArticle' and redirects with 303 to @/b/\<bearer\>?added@, the same for a new and an already stored URL.
Invalid input gives 422 with the page, the submitted values, and a message for each failed field.

A title edit runs 'submitTitle' and redirects with 303 to @/b/\<bearer\>@.
An invalid title gives 422 and a stale edit 409, both with the page and the submitted title, or with a notice when the article no longer exists.

A decodable submission that the grant doesn’t permit receives the invalid-link page, whether its values are valid or not.

The other bearer actions are not served yet, so they answer like an invalid link, with the same page as a request that matches no route.

'pageResult', 'submitResult', and 'titleResult' decide the responses to outcomes without effects.
A denial gives the invalid-link page; a busy collection gives 503 with @Retry-After: 1@; corrupt or unavailable storage gives the error page with 500 and an operator message naming the fault and the collection identifier, never the bearer.
HEAD requests route like GET, and Warp sends their headers without a body.

Every response carries 'securityHeaders'.
They disable caching, send no referrer, disable content-type sniffing, ask crawlers not to index or follow the page, and set a content security policy.
The policy allows no resources by default, so pages load no scripts, styles, images, or frames.
It also forbids a base URL, allows form submissions only to the same origin, and forbids framing the page, because @default-src@ does not cover these three directives.

A request that declares a body longer than 'bodyLimit' receives the too-large page with 413 before routing.
A form with a chunked body gives 411, because Warp reports the end of such a body even when the connection closed before the last chunk.
'readDeclaredBody' accepts only a body of the declared length, and any other gives 400, unless Warp notices the closed connection first and sends no response.

'serve' runs 'application' with 'serverSettings' for a configuration and a resolved collections directory, and reports the listener and public origin to the operator once Warp has bound the listener.
'serverSettings' configures Warp for a t'Listener' and an operator-message sink.
Warp answers malformed requests and uncaught exceptions itself, outside the application, so its exception-response hook renders the error pages with the same headers.
Its exception hook writes only a fixed message with the exception's type, never the exception's text or the request, and skips the exceptions that Warp's default hook skips, such as malformed requests and closed connections.

> serve config directory (Text.hPutStrLn stderr)
-}
module Eselsohr.Web.Server
    ( -- * Application
      application
    , pageResult
    , submitResult
    , titleResult

      -- * Response headers
    , securityHeaders
    , withSecurityHeaders

      -- * Request bodies
    , bodyLimit
    , readDeclaredBody

      -- * Running the server
    , serve
    , serverSettings
    , exceptionResponse
    ) where

import Bluefin.IO (runEff)
import Control.Exception (SomeAsyncException, SomeException (..), fromException, throw)
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Typeable (typeOf)
import Data.Word (Word64)
import Eselsohr.Config (Config (..), Listener (..), renderPublicOrigin)
import Eselsohr.Id (CollectionId, renderCollectionId)
import Eselsohr.Store (StoreFault (..))
import Eselsohr.Store.Runtime (Binding, CollectionDirectory, bindPresented, bindingCollection, withArticleReader, withArticleWriter, withGrantReader)
import Eselsohr.Web.Form (RejectedTitle (..), TitleInput, TitleProblem (..), decodeAddForm, decodeTitleForm)
import Eselsohr.Web.Handler (PageOutcome (..), SubmitOutcome (..), TitleOutcome (..), showPage, submitArticle, submitTitle)
import Eselsohr.Web.Html (Page (..), renderPage)
import Eselsohr.Web.Page (PageExtras (..), plainPage, renderBearerPage)
import Eselsohr.Web.Route (Action (..), Route (..), route)
import Network.HTTP.Types
import Network.Wai
import Network.Wai.Handler.Warp

------------------------------------------------------------------------
-- Application
------------------------------------------------------------------------

application :: (Text -> IO ()) -> CollectionDirectory -> Application
application logMessage directory = withSecurityHeaders $ \request respond -> do
    response <-
        if tooLarge (requestBodyLength request)
            then pure (pageResponse status413 BodyTooLargePage)
            else case route (requestMethod request) (pathInfo request) of
                Just DeletionNotice -> pure (pageResponse status200 DeletionNoticePage)
                Just (BearerPage presented) -> withBinding presented (servePage logMessage presented (extrasFor request))
                Just (BearerAction presented AddArticle) -> withBinding presented (serveAddition logMessage presented request)
                Just (BearerAction presented ChangeTitle) -> withBinding presented (serveTitleEdit logMessage presented request)
                Just (BearerAction presented _) -> withBinding presented (const (pure invalidLink))
                Nothing -> pure invalidLink
    respond response
  where
    withBinding presented use = maybe (pure invalidLink) use (bindPresented directory presented)
    tooLarge = \case
        KnownLength size -> size > bodyLimit
        ChunkedBody -> False

invalidLink :: Response
invalidLink = pageResponse status404 InvalidLinkPage

-- | The submission notice appears when the query names the @added@ flag.
extrasFor :: Request -> PageExtras
extrasFor request = plainPage{extrasSubmitted = any ((== "added") . fst) (queryString request)}

-- | Run the page handler with readers bound to the bearer, then log and respond as 'pageResult' decides.
servePage :: (Text -> IO ()) -> Text -> PageExtras -> Binding -> IO Response
servePage logMessage presented extras binding = do
    outcome <- runEff $ \io ->
        withGrantReader io binding $ \grants ->
            withArticleReader io binding $ \reader ->
                showPage grants reader
    respondWith logMessage (pageResult (bindingCollection binding) presented extras outcome)

-- | Read the add form and submit it, with the readers that show the page again when the addition is rejected.
serveAddition :: (Text -> IO ()) -> Text -> Request -> Binding -> IO Response
serveAddition logMessage presented request binding =
    withForm decodeAddForm request $ \(url, title) -> do
        outcome <- runEff $ \io ->
            withGrantReader io binding $ \grants ->
                withArticleReader io binding $ \reader ->
                    withArticleWriter io binding $ \writer ->
                        submitArticle grants reader writer url title
        respondWith logMessage (submitResult (bindingCollection binding) presented outcome)

-- | Read the title form and submit it, with the readers that show the page again when the edit is rejected.
serveTitleEdit :: (Text -> IO ()) -> Text -> Request -> Binding -> IO Response
serveTitleEdit logMessage presented request binding =
    withForm decodeTitleForm request $ \input -> do
        outcome <- runEff $ \io ->
            withGrantReader io binding $ \grants ->
                withArticleReader io binding $ \reader ->
                    withArticleWriter io binding $ \writer ->
                        submitTitle grants reader writer input
        respondWith logMessage (titleResult (bindingCollection binding) presented input outcome)

-- | Use the decoded form, or respond to a body that is chunked, does not have the declared length, or is undecodable.
withForm :: (ByteString -> Maybe form) -> Request -> (form -> IO Response) -> IO Response
withForm decode request use = case requestBodyLength request of
    ChunkedBody -> pure (pageResponse status411 BadRequestPage)
    KnownLength declared -> do
        body <- readDeclaredBody declared request
        maybe (pure badRequest) use (body >>= decode)

respondWith :: (Text -> IO ()) -> (Maybe Text, Response) -> IO Response
respondWith logMessage (message, response) = mapM_ logMessage message >> pure response

-- | The operator message, if any, and the response for a page outcome.
pageResult :: CollectionId -> Text -> PageExtras -> PageOutcome -> (Maybe Text, Response)
pageResult collection presented extras = \case
    PageShown view articles -> (Nothing, htmlResponse status200 (renderBearerPage presented extras view articles))
    PageDenied -> (Nothing, invalidLink)
    PageFault fault -> faultResult collection fault

-- | The redirect to the page with the submission notice, or the response to an addition that was not applied.
submitResult :: CollectionId -> Text -> SubmitOutcome -> (Maybe Text, Response)
submitResult collection presented = \case
    Submitted -> (Nothing, redirect ("/b/" <> presented <> "?added"))
    SubmitRejected input (PageShown view articles) -> (Nothing, htmlResponse status422 (renderBearerPage presented plainPage{extrasInput = input} view articles))
    SubmitRejected _ outcome -> pageResult collection presented plainPage outcome
    SubmitDenied -> (Nothing, invalidLink)
    SubmitFault fault -> faultResult collection fault

-- | The redirect to the page, or the response to an edit that was not applied.
titleResult :: CollectionId -> Text -> TitleInput -> TitleOutcome -> (Maybe Text, Response)
titleResult collection presented input = \case
    TitleChanged -> (Nothing, redirect ("/b/" <> presented))
    TitleRejected problem (PageShown view articles) -> (Nothing, htmlResponse (problemStatus problem) (renderBearerPage presented (extras problem) view articles))
    TitleRejected _ outcome -> pageResult collection presented plainPage outcome
    TitleDenied -> (Nothing, invalidLink)
    TitleMalformed -> (Nothing, badRequest)
    TitleFault fault -> faultResult collection fault
  where
    extras problem = plainPage{extrasTitle = Just (RejectedTitle input problem)}
    problemStatus = \case
        TitleInvalid -> status422
        TitleStale -> status409

faultResult :: CollectionId -> StoreFault -> (Maybe Text, Response)
faultResult collection = \case
    Busy -> (Nothing, mapResponseHeaders (("Retry-After", "1") :) (pageResponse status503 BusyPage))
    Corrupt -> (Just (faultMessage "has corrupt data"), pageResponse status500 ServerErrorPage)
    Unavailable -> (Just (faultMessage "is unavailable"), pageResponse status500 ServerErrorPage)
  where
    faultMessage problem = "Collection " <> renderCollectionId collection <> " " <> problem <> "."

-- | A redirect of a mutation to a root-relative path that the server generates.
redirect :: Text -> Response
redirect path = responseLBS status303 [(hLocation, encodeUtf8 path), (hContentLength, "0")] ""

badRequest :: Response
badRequest = pageResponse status400 BadRequestPage

-- | A fixed page with its content type and length, without the security headers.
pageResponse :: Status -> Page -> Response
pageResponse status = htmlResponse status . renderPage

htmlResponse :: Status -> LazyByteString.LazyByteString -> Response
htmlResponse status body = responseLBS status headers body
  where
    headers =
        [ (hContentType, "text/html; charset=utf-8")
        , (hContentLength, Char8.pack (show (LazyByteString.length body)))
        ]

------------------------------------------------------------------------
-- Response headers
------------------------------------------------------------------------

securityHeaders :: ResponseHeaders
securityHeaders =
    [ ("Cache-Control", "no-store")
    , ("Referrer-Policy", "no-referrer")
    , ("X-Content-Type-Options", "nosniff")
    , ("X-Robots-Tag", "noindex, nofollow")
    , ("Content-Security-Policy", "default-src 'none'; base-uri 'none'; form-action 'self'; frame-ancestors 'none'")
    ]

-- | Add the security headers to every response, replacing headers of the same names.
withSecurityHeaders :: Middleware
withSecurityHeaders app request respond = app request (respond . addSecurityHeaders)

addSecurityHeaders :: Response -> Response
addSecurityHeaders = mapResponseHeaders $ \headers ->
    securityHeaders <> filter ((`notElem` map fst securityHeaders) . fst) headers

------------------------------------------------------------------------
-- Request bodies
------------------------------------------------------------------------

-- | 160 KiB, which admits a title and URL at their input limits in four-byte characters, each percent-encoded.
bodyLimit :: Word64
bodyLimit = 160 * 1024

-- | Read the whole request body, or 'Nothing' if it is shorter than declared or as soon as it is longer.
readDeclaredBody :: Word64 -> Request -> IO (Maybe ByteString)
readDeclaredBody declared request = go 0 []
  where
    go size chunks = getRequestBodyChunk request >>= next size chunks
    next size chunks chunk
        | ByteString.null chunk = pure (if size == declared then Just (ByteString.concat (reverse chunks)) else Nothing)
        | size' > declared = pure Nothing
        | otherwise = go size' (chunk : chunks)
      where
        size' = size + fromIntegral (ByteString.length chunk)

------------------------------------------------------------------------
-- Running the server
------------------------------------------------------------------------

-- | Serve until the process ends; failing to resolve or bind the listener throws an 'IOError'.
serve :: Config -> CollectionDirectory -> (Text -> IO ()) -> IO ()
serve config directory logMessage = runSettings (setBeforeMainLoop (logMessage started) settings) (application logMessage directory)
  where
    listener = configListener config
    settings = serverSettings listener logMessage
    started = "Eselsohr listens on " <> address listener <> " for " <> renderPublicOrigin (configPublicOrigin config) <> "."
    address (Listener host port)
        | Text.any (== ':') host = "[" <> host <> "]:" <> Text.pack (show port)
        | otherwise = host <> ":" <> Text.pack (show port)

serverSettings :: Listener -> (Text -> IO ()) -> Settings
serverSettings listener logMessage =
    setHost (fromString (Text.unpack (listenerHost listener)))
        . setPort (listenerPort listener)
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
