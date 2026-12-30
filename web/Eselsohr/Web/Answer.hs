{- |
Module      : Eselsohr.Web.Answer
Description : Answering a request with the capabilities of its bearer

'answer' performs no IO except through its arguments: the collections of a host, a stream for operator messages, the capability to find titles if there is one, the action that reads the next chunk of the body, and the one that takes a place for an import or an export.
A malformed bearer is rejected before any file is opened.

A body that can’t be decoded gives 400 before any call of the Store, and any other submission that the grant doesn’t permit the invalid-link page, whether its values are valid or not.
Every addition through a used-up link gives 409.
Otherwise, invalid texts of an article and an unconfirmed deletion of the collection give 422, and a conflict with the stored state 409, each with a page that names the problem.
A rejected addition or edit also shows the submitted values again.

An import differs from the other submissions, because its body is larger: the grant is checked before the body is read, and the body only with a place.
A file without bookmarks or with too many gives 422, and one that exceeds the quota 409.

An applied submission gives a redirect, except for a new link, because the redirect would need the bearer of someone else, and for the report of an import.
The redirect is rendered from the presented bearer and the view, so nothing else of the request reaches it.
It is the same for a deleted and a missing article, for a revoked and a missing link, and, without ReadArticles, for a new and a stored URL.
If the deletion also ended the grant, the redirect leads to a notice that needs no bearer.
Only the opening of a one-time link redirects to another bearer, which replaces the presented one.

A denial gives the invalid-link page, a busy collection 503, and corrupt or unavailable storage 500 with an operator message that names the collection, never the bearer.
A one-time link that nobody has opened gives the page that offers this at each address with a GET route.

A body that is declared longer than 'bodyLimit', or for an import than 'importLimit', gives 413 before any other check.
A form with a chunked body gives 411, because it declares no length that the received body could be compared with.
A body of another length than the declared one gives 400, unless Warp notices the closed connection first and sends no response.

Responses are built from values only, because one that streams or names a file would run IO after the answer.
The text of an export is created while it is sent, so it has no declared length.
-}
module Eselsohr.Web.Answer
    ( answer
    , pageResponse
    , bodyLimit
    , importLimit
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
import Eselsohr.BookmarkFile (renderBookmarkFile)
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
import Eselsohr.Web.Handler (CreatedLink (..), DeletionOutcome (..), ImportOutcome (..), Outcome (..), PageContent (..), Reserved (..), Shown (..), showDeletion, showExport, showFeed, showImport, showLinks, showPage, showShared, showUsable, submitAddition, submitCollectionDeletion, submitDeletion, submitEdit, submitImport, submitLink, submitOpening, submitRevocation, submitState)
import Eselsohr.Web.ImportPage (ImportProblem (..), renderImportPage, renderReport)
import Eselsohr.Web.LinksPage (renderLinksPage)
import Eselsohr.Web.NewLinkPage (renderNewLinkPage)
import Eselsohr.Web.OpeningPage (renderOpeningPage)
import Eselsohr.Web.Route (Action (..), Route (..), bearerPath, route)
import Eselsohr.Web.SharePage (renderSharePage)
import Eselsohr.Web.Upload (uploadedFile)
import Eselsohr.Web.View (parseNotices, parseProposed, parseRevoked, parseShared, parseView, renderAdded, renderOpened)
import Network.HTTP.Types
import Network.Wai (Request, RequestBodyLength (..), Response, mapResponseHeaders, pathInfo, queryString, requestBodyLength, requestHeaders, requestMethod, responseLBS)

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

{- | Answer a request, whose body is read only with the action for its next chunk.
The action for a place returns 'Nothing' if none becomes free in time, and otherwise the one that reads the next chunk of a file, which ends early if this takes too long.
Whoever calls this function gives the place back after sending the response.
-}
answer :: forall e1 e2 e3 es. (e1 <: es, e2 <: es, e3 <: es) => PublicOrigin -> Collections e1 -> Yield Text e2 -> Maybe (PublicWeb e3) -> Eff es ByteString -> (CollectionId -> Eff es (Maybe (Eff es ByteString))) -> Request -> Eff es Response
answer origin collections messages web nextChunk takePlace request
    | tooLarge size = pure (pageResponse status413 BodyTooLargePage)
    | otherwise = case destination of
        Nothing -> pure invalidLink
        Just Start -> pure (pageResponse status200 StartPage)
        Just DeletionNotice -> pure (pageResponse status200 DeletionNoticePage)
        Just CollectionDeletionNotice -> pure (pageResponse status200 CollectionDeletionNoticePage)
        Just (BearerPage bearer) ->
            showing
                usualFaults
                bearer
                (\presented -> showPage (presentedReader presented) view Nothing)
                (ownPage bearer (Visited (parseNotices query) (parseProposed query)))
        Just (SharePage bearer) ->
            showing
                usualFaults
                bearer
                (\presented -> showShared (presentedReader presented) view (parseShared query))
                (reservedResponse (htmlResponse status200) (ownPage bearer) (uncurry (renderSharePage bearer view)))
        Just (LinksPage bearer) ->
            showing
                usualFaults
                bearer
                (\presented -> showLinks (presentedReader presented) (presentedInspector presented) view)
                (reservedResponse (htmlResponse status200) (ownPage bearer) (uncurry (renderLinksPage bearer (viewPage view) (parseRevoked query))))
        Just (DeletionPage bearer) ->
            showing
                usualFaults
                bearer
                (\presented -> showDeletion (presentedReader presented) view)
                (reservedResponse (htmlResponse status200) (ownPage bearer) (renderDeletionPage bearer False))
        Just (ImportPage bearer) ->
            showing
                usualFaults
                bearer
                (\presented -> showImport (presentedReader presented) view)
                (reservedResponse (htmlResponse status200) (ownPage bearer) (\() -> renderImportPage bearer Nothing))
        Just (Export bearer) ->
            showing
                transferFaults
                bearer
                (\presented -> showExport (presentedReader presented) (isJust <$> takePlace (presentedCollection presented)) view)
                (reservedResponse fileResponse (ownPage bearer) renderBookmarkFile)
        Just (Feed bearer) -> withPresented bearer $ \presented ->
            showingTo
                presented
                usualFaults
                bearer
                (showFeed (presentedReader presented) view)
                (reservedResponse (feedResponse request) (ownPage bearer) (uncurry (renderFeed origin (presentedCollection presented))))
        Just (BearerAction bearer action) -> withPresented bearer (perform bearer action)
  where
    destination = route (requestMethod request) (pathInfo request)
    size = requestBodyLength request
    query = queryString request
    view = parseView query

    ownPage :: Text -> Occasion -> PageContent -> Response
    ownPage bearer = contentResponse bearer (if isJust web then TitleOptional else TitleRequired)

    withPresented :: Text -> (Presented e1 -> Eff es Response) -> Eff es Response
    withPresented bearer use = maybe (pure invalidLink) use (present collections bearer)

    showing :: FaultPages -> Text -> (Presented e1 -> DescribedGrant -> Eff es (Either Failure content)) -> (content -> Response) -> Eff es Response
    showing faults bearer content result = withPresented bearer $ \presented -> showingTo presented faults bearer (content presented) result

    showingTo :: Presented e1 -> FaultPages -> Text -> (DescribedGrant -> Eff es (Either Failure content)) -> (content -> Response) -> Eff es Response
    showingTo presented faults bearer content result =
        showUsable (presentedGrant presented) (presentedOfferer presented) content
            >>= respondWith faults messages (presentedCollection presented) (shownResponse bearer result)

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
        ImportBookmarks -> case size of
            ChunkedBody -> pure lengthRequired
            KnownLength declared ->
                submitImport grants (presentedImporter presented) (receiveFile declared (presentedCollection presented))
                    >>= respondWith transferFaults messages (presentedCollection presented) (importResponse bearer)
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

    -- The file of an import, or the response if there is none.
    receiveFile :: Word64 -> CollectionId -> Eff es (Either Failure (Either Response ByteString))
    receiveFile declared collection =
        takePlace collection >>= \case
            Nothing -> pure (Left (Fault Busy))
            Just nextPart -> Right . maybe (Left (pageResponse status400 FileNotReceivedPage)) fileIn <$> readDeclaredBody declared nextPart

    fileIn = maybe (Left badRequest) Right . (lookup hContentType (requestHeaders request) >>=) . flip (uploadedFile "file")

    tooLarge = \case
        KnownLength declared -> declared > (case destination of Just (BearerAction _ ImportBookmarks) -> importLimit; _ -> bodyLimit)
        ChunkedBody -> False

------------------------------------------------------------------------
-- Request bodies
------------------------------------------------------------------------

{- | Admits a title with a URL or with tags at their input limits in four-byte characters, each percent-encoded.
The files for reverse proxies in contrib/ set the same limit.
-}
bodyLimit :: Word64
bodyLimit = 160 * 1024

-- | Admits a file of 16 MB, which is enough for 5,000 bookmarks with icons of 3 KB. The files for reverse proxies set the same limit for the address of an import.
importLimit :: Word64
importLimit = 16 * 1024 * 1024

withForm :: RequestBodyLength -> Eff es ByteString -> (ByteString -> Maybe form) -> (form -> Eff es Response) -> Eff es Response
withForm size nextChunk decode use = case size of
    ChunkedBody -> pure lengthRequired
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

usualFaults, openingFaults, transferFaults :: FaultPages
usualFaults = FaultPages BusyPage ServerErrorPage
openingFaults = FaultPages BusyOpeningPage FailedOpeningPage
transferFaults = FaultPages BusyTransferPage ServerErrorPage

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

importResponse :: Text -> ImportOutcome Response -> Response
importResponse bearer = \case
    FileRefused response -> response
    ImportRejected problem -> htmlResponse (case problem of UnusableFile _ -> status422; TooFewPlaces _ _ -> status409) (renderImportPage bearer (Just problem))
    ImportFinished report -> htmlResponse status200 (renderReport bearer report)

-- | The header makes a browser save the file, whose texts others have chosen, instead of showing it.
fileResponse :: LazyByteString.LazyByteString -> Response
fileResponse = responseLBS status200 [(hContentType, "text/html; charset=utf-8"), ("Content-Disposition", "attachment; filename=\"bookmarks.html\"")]

invalidLink :: Response
invalidLink = pageResponse status404 InvalidLinkPage

-- | A redirect to a path that the server generates.
redirect :: Text -> Response
redirect path = responseLBS status303 [(hLocation, encodeUtf8 path), (hContentLength, "0")] ""

badRequest, lengthRequired :: Response
badRequest = pageResponse status400 BadRequestPage
lengthRequired = pageResponse status411 BadRequestPage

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
