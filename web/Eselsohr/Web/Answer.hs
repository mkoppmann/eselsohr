{- |
Module      : Eselsohr.Web.Answer
Description : Answering a request with the capabilities of its bearer

'answer' performs no IO except through its arguments: the collections of a host, a stream for operator messages, the capability to find titles if there is one, and the action that reads the next chunk of the body.
A malformed bearer is rejected before any file is opened.

A body that can’t be decoded gives 400 before any call of the Store, and any other submission that the grant doesn’t permit the invalid-link page, whether its values are valid or not.
Every addition through a used-up link gives 409.
Otherwise, invalid texts of an article and an unconfirmed deletion of the collection give 422, and a conflict with the stored state 409, each with a page that names the problem.
A rejected addition or edit also shows the submitted values again.

An applied submission gives a redirect, except for a new link, because the redirect would need the bearer of someone else.
The redirect is rendered from the presented bearer and the view, so nothing else of the request reaches it.
It is the same for a deleted and a missing article, for a revoked and a missing link, and, without ReadArticles, for a new and a stored URL.
If the deletion also ended the grant, the redirect leads to a notice that needs no bearer.
Only the opening of a one-time link redirects to another bearer, which replaces the presented one.

A denial gives the invalid-link page, a busy collection 503, and corrupt or unavailable storage 500 with an operator message that names the collection, never the bearer.
A one-time link that nobody has opened gives the page that offers this at each address with a GET route.

A body that is declared longer than 'bodyLimit' gives 413 before routing.
A form with a chunked body gives 411, because it declares no length that the received body could be compared with.
A body of another length than the declared one gives 400, unless Warp notices the closed connection first and sends no response.

Responses are built from values only, because one that streams or names a file would run IO after the answer.
-}
module Eselsohr.Web.Answer
    ( answer
    , pageResponse
    , bodyLimit
    , readDeclaredBody
    ) where

import Bluefin.Capability.Yield (Yield, yield)
import Bluefin.Eff (Eff, type (<:))
import Control.Monad ((>=>))
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word64)
import Eselsohr.Capability (Scope (..))
import Eselsohr.Config (PublicOrigin, bearerUrl)
import Eselsohr.Fetch (PublicWeb)
import Eselsohr.Id (CollectionId, renderCollectionId)
import Eselsohr.Listing (View (..))
import Eselsohr.Store (DescribedGrant, Failure (..), GrantSummary (..), IssuedLink (..), StoreFault (..))
import Eselsohr.Store.Runtime (Collections, Presented (..), present)
import Eselsohr.Web.Address (linksAddress, listAddress, returnAddress)
import Eselsohr.Web.BearerPage (Occasion (..), renderBearerPage)
import Eselsohr.Web.DeletionPage (renderDeletionPage)
import Eselsohr.Web.Feed (renderFeed)
import Eselsohr.Web.FixedPage (FixedPage (..), renderFixedPage)
import Eselsohr.Web.Form (AddProblem (..), EditProblem (..), RejectedEdit (..), TitleRule (..), decodeAddForm, decodeConfirmation, decodeDeleteForm, decodeEditForm, decodeLinkForm, decodeOpeningForm, decodeRevokeForm, decodeStateForm)
import Eselsohr.Web.Handler (CreatedLink (..), DeletionOutcome (..), Outcome (..), PageContent (..), Reserved (..), Shown (..), showDeletion, showFeed, showLinks, showPage, showShared, showUsable, submitAddition, submitCollectionDeletion, submitDeletion, submitEdit, submitLink, submitOpening, submitRevocation, submitState)
import Eselsohr.Web.LinksPage (renderLinksPage)
import Eselsohr.Web.NewLinkPage (renderNewLinkPage)
import Eselsohr.Web.OpeningPage (renderOpeningPage)
import Eselsohr.Web.Route (Action (..), Route (..), bearerPath, route)
import Eselsohr.Web.SharePage (renderSharePage)
import Eselsohr.Web.View (parseNotices, parseProposed, parseRevoked, parseShared, parseView, renderAdded, renderOpened)
import Network.HTTP.Types
import Network.Wai (Request, RequestBodyLength (..), Response, mapResponseHeaders, pathInfo, queryString, requestBodyLength, requestHeaders, requestMethod, responseLBS)

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

-- | Answer a request, whose body is read only with the given action.
answer :: forall e1 e2 e3 es. (e1 <: es, e2 <: es, e3 <: es) => PublicOrigin -> Collections e1 -> Yield Text e2 -> Maybe (PublicWeb e3) -> Eff es ByteString -> Request -> Eff es Response
answer origin collections messages web nextChunk request
    | tooLarge size = pure (pageResponse status413 BodyTooLargePage)
    | otherwise = case route (requestMethod request) (pathInfo request) of
        Nothing -> pure invalidLink
        Just Start -> pure (pageResponse status200 StartPage)
        Just DeletionNotice -> pure (pageResponse status200 DeletionNoticePage)
        Just CollectionDeletionNotice -> pure (pageResponse status200 CollectionDeletionNoticePage)
        Just (BearerPage bearer) ->
            showing
                bearer
                (\presented -> showPage (presentedReader presented) view Nothing)
                (ownPage bearer (Visited (parseNotices query) (parseProposed query)))
        Just (SharePage bearer) ->
            showing
                bearer
                (\presented -> showShared (presentedReader presented) view (parseShared query))
                (reservedResponse (htmlResponse status200) (ownPage bearer) (uncurry (renderSharePage bearer view)))
        Just (LinksPage bearer) ->
            showing
                bearer
                (\presented -> showLinks (presentedReader presented) (presentedInspector presented) view)
                (reservedResponse (htmlResponse status200) (ownPage bearer) (uncurry (renderLinksPage bearer (viewPage view) (parseRevoked query))))
        Just (DeletionPage bearer) ->
            showing
                bearer
                (\presented -> showDeletion (presentedReader presented) view)
                (reservedResponse (htmlResponse status200) (ownPage bearer) (renderDeletionPage bearer False))
        Just (Feed bearer) -> withPresented bearer $ \presented ->
            showingTo
                presented
                bearer
                (showFeed (presentedReader presented) view)
                (reservedResponse (feedResponse request) (ownPage bearer) (uncurry (renderFeed origin (presentedCollection presented))))
        Just (BearerAction bearer action) -> withPresented bearer (perform bearer action)
  where
    size = requestBodyLength request
    query = queryString request
    view = parseView query

    ownPage :: Text -> Occasion -> PageContent -> Response
    ownPage bearer = contentResponse bearer (if isJust web then TitleOptional else TitleRequired)

    withPresented :: Text -> (Presented e1 -> Eff es Response) -> Eff es Response
    withPresented bearer use = maybe (pure invalidLink) use (present collections bearer)

    showing :: Text -> (Presented e1 -> DescribedGrant -> Eff es (Either Failure content)) -> (content -> Response) -> Eff es Response
    showing bearer content result = withPresented bearer $ \presented -> showingTo presented bearer (content presented) result

    showingTo :: Presented e1 -> Text -> (DescribedGrant -> Eff es (Either Failure content)) -> (content -> Response) -> Eff es Response
    showingTo presented bearer content result =
        showUsable (presentedGrant presented) (presentedOfferer presented) content
            >>= respondWith usualFaults messages (presentedCollection presented) (shownResponse bearer result)

    perform :: Text -> Action -> Presented e1 -> Eff es Response
    perform bearer action presented = case action of
        -- A new article is the first of its list.
        AddArticle ->
            submission decodeAddForm (submitAddition grants reader writer web view{viewPage = 1}) $
                outcomeResponse own (\() -> redirect (bearerPath bearer <> renderAdded (viewFilter view)))
        EditArticle -> submission decodeEditForm (submitEdit grants reader writer view) (outcomeResponse own (\() -> backToList))
        ChangeReadState -> submission decodeStateForm (submitState grants reader writer view) (outcomeResponse own (\() -> backToList))
        DeleteArticle ->
            submission decodeDeleteForm (submitDeletion grants writer) $ \case
                WholeCollection -> backToList
                OneArticle _ -> redirect "/deleted"
        IssueLink ->
            submission decodeLinkForm (submitLink grants reader (presentedIssuer presented) view) $
                outcomeResponse own (createdResponse origin bearer view)
        RevokeLink ->
            submission decodeRevokeForm (submitRevocation grants (presentedRevoker presented)) $
                \() -> redirect (linksAddress bearer (parseRevoked query) (viewPage view))
        DeleteCollection ->
            submission decodeConfirmation (submitCollectionDeletion grants reader (presentedDeleter presented) view) $ \case
                CollectionDeleted -> redirect "/deleted/collection"
                DeletionUnconfirmed content -> reservedResponse (htmlResponse status422) own (renderDeletionPage bearer True) content
        OpenLink ->
            submission decodeOpeningForm (submitOpening grants (presentedOpener presented)) $
                \opened -> redirect (bearerPath opened <> renderOpened)
      where
        grants = presentedGrant presented
        reader = presentedReader presented
        writer = presentedWriter presented
        own = ownPage bearer
        backToList = redirect (listAddress bearer view)
        faults = if action == OpenLink then openingFaults else usualFaults

        submission :: (ByteString -> Maybe form) -> (form -> Eff es (Either Failure outcome)) -> (outcome -> Response) -> Eff es Response
        submission decode submit result =
            withForm size nextChunk decode (submit >=> respondWith faults messages (presentedCollection presented) result)

    tooLarge = \case
        KnownLength declared -> declared > bodyLimit
        ChunkedBody -> False

------------------------------------------------------------------------
-- Request bodies
------------------------------------------------------------------------

{- | Admits a title with a URL or with tags at their input limits in four-byte characters, each percent-encoded.
The files for reverse proxies in contrib/ set the same limit.
-}
bodyLimit :: Word64
bodyLimit = 160 * 1024

withForm :: RequestBodyLength -> Eff es ByteString -> (ByteString -> Maybe form) -> (form -> Eff es Response) -> Eff es Response
withForm size nextChunk decode use = case size of
    ChunkedBody -> pure (pageResponse status411 BadRequestPage)
    KnownLength declared -> do
        body <- readDeclaredBody declared nextChunk
        maybe (pure badRequest) use (body >>= decode)

-- | Read a whole body, or 'Nothing' if it is shorter than declared or as soon as it is longer.
readDeclaredBody :: Word64 -> Eff es ByteString -> Eff es (Maybe ByteString)
readDeclaredBody declared nextChunk = go declared []
  where
    go missing chunks = do
        chunk <- nextChunk
        case fromIntegral (ByteString.length chunk) of
            0 -> pure (if missing == 0 then Just (ByteString.concat (reverse chunks)) else Nothing)
            size | size <= missing -> go (missing - size) (chunk : chunks)
            _ -> pure Nothing

------------------------------------------------------------------------
-- Responses
------------------------------------------------------------------------

-- | The pages for a busy collection and for corrupt or unavailable storage.
data FaultPages = FaultPages FixedPage FixedPage

usualFaults, openingFaults :: FaultPages
usualFaults = FaultPages BusyPage ServerErrorPage
openingFaults = FaultPages BusyOpeningPage FailedOpeningPage

respondWith :: (e <: es) => FaultPages -> Yield Text e -> CollectionId -> (outcome -> Response) -> Either Failure outcome -> Eff es Response
respondWith pages messages collection result = \case
    Right outcome -> pure (result outcome)
    Left failure -> do
        let (message, response) = failureResult pages collection failure
        mapM_ (yield messages) message
        pure response

-- | The operator message, if any, and the response for a denial or a fault, which differ between routes only in the pages for a fault.
failureResult :: FaultPages -> CollectionId -> Failure -> (Maybe Text, Response)
failureResult (FaultPages busy failed) collection = \case
    Denied -> (Nothing, invalidLink)
    Fault Busy -> (Nothing, mapResponseHeaders (("Retry-After", "1") :) (pageResponse status503 busy))
    Fault Corrupt -> serverError "has corrupt data"
    Fault Unavailable -> serverError "is unavailable"
  where
    serverError problem = (Just ("Collection " <> renderCollectionId collection <> " " <> problem <> "."), pageResponse status500 failed)

-- | The response to an applied submission, or the page of the bearer for one that changed nothing.
outcomeResponse :: (Occasion -> PageContent -> Response) -> (done -> Response) -> Outcome done -> Response
outcomeResponse own applied = \case
    Applied done -> applied done
    Rejected occasion content -> own occasion content

-- | The page with the new link, from which the holder returns to the article if the link is limited to one.
createdResponse :: PublicOrigin -> Text -> View -> CreatedLink -> Response
createdResponse origin bearer view (CreatedLink grant request link) =
    htmlResponse status200 (renderNewLinkPage back (viewLimits view) (bearerUrl origin (issuedBearer link)) request link)
  where
    back = returnAddress bearer view grant $ case summaryScope (issuedGrant link) of
        WholeCollection -> Nothing
        OneArticle identifier -> Just identifier

invalidLink :: Response
invalidLink = pageResponse status404 InvalidLinkPage

-- | A redirect to a path that the server generates.
redirect :: Text -> Response
redirect path = responseLBS status303 [(hLocation, encodeUtf8 path), (hContentLength, "0")] ""

badRequest :: Response
badRequest = pageResponse status400 BadRequestPage

-- | A fixed page without the security headers.
pageResponse :: Status -> FixedPage -> Response
pageResponse status = htmlResponse status . renderFixedPage

contentResponse :: Text -> TitleRule -> Occasion -> PageContent -> Response
contentResponse bearer titleRule occasion (PageContent own readable) =
    htmlResponse status (renderBearerPage bearer titleRule occasion own readable)
  where
    status = case occasion of
        Visited _ _ -> status200
        AdditionRejected _ (InvalidEntries _) -> status422
        AdditionRejected _ _ -> status409
        EditRejected (RejectedInput _ (InvalidFields _)) -> status422
        EditRejected _ -> status409
        NoLinkCreated _ -> status409

-- | The given response, or the page of a one-time link that nobody has opened.
shownResponse :: Text -> (content -> Response) -> Shown content -> Response
shownResponse bearer result = \case
    Shown content -> result content
    OpeningOffered unopened value -> htmlResponse status200 (renderOpeningPage bearer unopened value)

-- | The page that the given function renders, or the page of the bearer for a holder who doesn’t get it.
reservedResponse :: (LazyByteString.LazyByteString -> Response) -> (Occasion -> PageContent -> Response) -> (content -> LazyByteString.LazyByteString) -> Reserved content -> Response
reservedResponse respond own render = \case
    Reserved content -> respond (render content)
    OwnPage content -> own (Visited [] Nothing) content

-- | The feed, or 304 without it for a feed reader that already has it and names its hash.
feedResponse :: Request -> LazyByteString.LazyByteString -> Response
feedResponse request feed
    | any (`elem` [hash, "*"]) known = responseLBS status304 [(hETag, hash)] ""
    | otherwise = mapResponseHeaders ((hETag, hash) :) (contentTyped "application/atom+xml; charset=utf-8" status200 feed)
  where
    hash = "\"" <> Base64.encode (SHA256.hashlazy feed) <> "\""
    -- A proxy can mark the hash as weak with this prefix, which makes no difference here.
    known = [fromMaybe tag (ByteString.stripPrefix "W/" tag) | (name, tags) <- requestHeaders request, name == hIfNoneMatch, tag <- map Char8.strip (Char8.split ',' tags)]

htmlResponse :: Status -> LazyByteString.LazyByteString -> Response
htmlResponse = contentTyped "text/html; charset=utf-8"

contentTyped :: ByteString -> Status -> LazyByteString.LazyByteString -> Response
contentTyped contentType status body = responseLBS status [(hContentType, contentType), (hContentLength, Char8.pack (show (LazyByteString.length body)))] body
