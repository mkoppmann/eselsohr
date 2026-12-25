{- |
Module      : Eselsohr.Web.Answer
Description : Answering a request with the capabilities of its bearer

'answer' answers one request of the routes of "Eselsohr.Web.Route".
It receives the public origin, the collections of a host, a stream for operator messages, and the action that reads the next chunk of the request body, and performs no other IO.
It serves the notices after a deletion, the page of each bearer, the page with the forms for links, the list of issued links, the page that deletes the collection, and the submissions of all their forms.
Bearer routes pass the presented text to 'present', which rejects text that is not a well-formed bearer before any file is opened.

A bearer page comes from 'showPage' of "Eselsohr.Web.Handler", which receives only the two readers of the presented bearer and so can’t write, and is rendered with "Eselsohr.Web.Page".
'parseView' reads the list and the page number from the query, the @added@ flag adds the fixed submission notice, and other query parameters are ignored.
It also reads the view from the query of a submission, for every grant, although only the page of a whole-collection reader depends on it.
A redirect to the page of the bearer is rendered from the presented bearer and this view, so nothing else of the request reaches it.

The page with the forms for links comes from 'showShared' in the same way and is rendered with "Eselsohr.Web.SharePage".
The list of links comes from 'showLinks' and is rendered with "Eselsohr.Web.LinksPage"; the page number in its query counts the pages of this list.
The page that deletes the collection comes from 'showDeletion' and is rendered with "Eselsohr.Web.DeletionPage".

Submissions are read and decoded with "Eselsohr.Web.Form" before any Store call; an undecodable body gives 400.

An addition runs 'submitArticle' and redirects with 303 to the first page of the list with the @added@ flag, such as @/b/\<bearer\>?added@, for a grant without ReadArticles also if the collection already contains the URL.
A grant with ReadArticles receives 409 for such a URL, every grant that may add receives 409 for a full collection, and invalid input gives 422, each with the same page of the list, the submitted values, and a message for each problem.

A title edit runs 'submitTitle' and redirects with 303 to the submitted view, such as @/b/\<bearer\>?all&page=2@.
An invalid title gives 422 and a stale edit 409, both with the page that lists the article and the submitted title, or with the submitted view and a notice when the article no longer exists.
A read-state edit runs 'submitState' and answers like a title edit that is applied or stale, but has no text to show again.

A decodable submission that the grant doesn’t permit receives the invalid-link page, whether its values are valid or not.

A deletion runs 'submitDeletion' and redirects with 303 to the submitted view, the same for a stored and a missing article.
If the scope of the grant is the article, the deletion also removed the grant, so it redirects to the deletion notice at @/deleted@ instead.

A request for a link runs 'submitLink' and is the only mutation without a redirect, which would need the new bearer in its address or in storage.
The response is the page of "Eselsohr.Web.LinkPage", whose URL consists of the public origin and the new bearer, or 409 with the submitted view and a message if the article is gone or the collection has no place for the link.

A revocation runs 'submitRevocation' and redirects with 303 to the submitted page of the list of links, the same for a revoked and a missing one.

A deletion of the collection runs 'submitCollectionDeletion' and redirects with 303 to the notice at @/deleted/collection@, because the bearer no longer works.
Without a confirmation the owner receives 422 and the same page with a message.

A denial gives the invalid-link page; a busy collection gives 503 with @Retry-After: 1@; corrupt or unavailable storage gives the error page with 500 and an operator message naming the fault and the collection identifier, never the bearer.
HEAD requests route like GET, and Warp sends their headers without a body.

A request that declares a body longer than 'bodyLimit' receives the too-large page with 413 before routing.
A form with a chunked body gives 411, because it declares no length that the received body could be compared with.
'readDeclaredBody' accepts only a body of the declared length, and any other gives 400, unless Warp notices the closed connection first and sends no response.

Responses are built from values only, because one that streams or names a file would run IO after the answer.
'pageResponse' builds the response with a fixed page, also for the server’s own error responses.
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
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word64)
import Eselsohr.Capability (Scope (..))
import Eselsohr.Config (PublicOrigin, bearerUrl)
import Eselsohr.Id (CollectionId, renderCollectionId)
import Eselsohr.Listing (Filter, View (..))
import Eselsohr.Store (Failure (..), GrantView (..), IssuedLink (..), StoreFault (..))
import Eselsohr.Store.Runtime (Collections, Presented (..), present)
import Eselsohr.Web.DeletionPage (renderDeletionPage)
import Eselsohr.Web.Form (AddInput (..), AddProblem (..), RejectedEdit (..), TitleProblem (..), decodeAddForm, decodeConfirmation, decodeDeleteForm, decodeLinkForm, decodeRevokeForm, decodeStateForm, decodeTitleForm)
import Eselsohr.Web.Handler (ChangeOutcome (..), DeletionContent (..), DeletionOutcome (..), LinkOutcome (..), LinksContent (..), PageContent (..), SharedContent (..), SubmitOutcome (..), showDeletion, showLinks, showPage, showShared, submitArticle, submitCollectionDeletion, submitDeletion, submitLink, submitRevocation, submitState, submitTitle)
import Eselsohr.Web.Html (Page (..), renderPage)
import Eselsohr.Web.LinkPage (renderLinkPage)
import Eselsohr.Web.LinksPage (linksAddress, renderLinksPage)
import Eselsohr.Web.Page (PageExtras (..), listAddress, plainPage, renderBearerPage, returnAddress)
import Eselsohr.Web.Route (Action (..), Route (..), route)
import Eselsohr.Web.SharePage (renderSharePage)
import Eselsohr.Web.View (parseShared, parseView, renderAdded)
import Network.HTTP.Types
import Network.Wai (Request, RequestBodyLength (..), Response, mapResponseHeaders, pathInfo, queryString, requestBodyLength, requestMethod, responseLBS)

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

-- | Answer a request, whose body is read only with the given action.
answer :: forall e1 e2 es. (e1 <: es, e2 <: es) => PublicOrigin -> Collections e1 -> Yield Text e2 -> Eff es ByteString -> Request -> Eff es Response
answer origin collections messages nextChunk request
    | tooLarge size = pure (pageResponse status413 BodyTooLargePage)
    | otherwise = case route (requestMethod request) (pathInfo request) of
        Just DeletionNotice -> pure (pageResponse status200 DeletionNoticePage)
        Just CollectionDeletionNotice -> pure (pageResponse status200 CollectionDeletionNoticePage)
        Just (BearerPage bearer) -> withPresented bearer $ \(Presented collection grants reader _ _ _ _ _) ->
            showPage grants reader view Nothing >>= respondWith messages collection (contentResponse status200 bearer plainPage{extrasSubmitted = added})
        Just (SharePage bearer) -> withPresented bearer $ \(Presented collection grants reader _ _ _ _ _) ->
            showShared grants reader view (parseShared (queryString request)) >>= respondWith messages collection (sharedResult bearer view)
        Just (LinksPage bearer) -> withPresented bearer $ \(Presented collection grants reader _ _ inspector _ _) ->
            showLinks grants reader inspector view >>= respondWith messages collection (linksResult bearer (viewPage view))
        Just (DeletionPage bearer) -> withPresented bearer $ \(Presented collection grants reader _ _ _ _ _) ->
            showDeletion grants reader view >>= respondWith messages collection (deletionResult bearer)
        Just (BearerAction bearer action) -> withPresented bearer $ \(Presented collection grants reader writer issuer _ revoker deleter) -> do
            let submission :: (ByteString -> Maybe form) -> (form -> Eff es (Either Failure outcome)) -> (outcome -> Response) -> Eff es Response
                submission decode submit result = withForm size nextChunk decode (submit >=> respondWith messages collection result)
            case action of
                AddArticle -> submission decodeAddForm (uncurry (submitArticle grants reader writer firstPage)) (submitResult bearer (viewFilter view))
                ChangeTitle -> submission decodeTitleForm (submitTitle grants reader writer view) (changeResult bearer view)
                ChangeReadState -> submission decodeStateForm (submitState grants reader writer view) (changeResult bearer view)
                DeleteArticle -> submission decodeDeleteForm (submitDeletion grants writer) (deleteResult bearer view)
                IssueLink -> submission decodeLinkForm (submitLink grants reader issuer view) (linkResult origin bearer view)
                RevokeLink -> submission decodeRevokeForm (submitRevocation grants revoker) (\() -> redirect (linksAddress bearer (viewPage view)))
                DeleteCollection -> submission decodeConfirmation (submitCollectionDeletion grants reader deleter view) (collectionDeletionResult bearer)
        Nothing -> pure invalidLink
  where
    size = requestBodyLength request
    view = parseView (queryString request)
    -- A new article is the first of its list.
    firstPage = view{viewPage = 1}
    added = any ((== "added") . fst) (queryString request)
    withPresented bearer use = maybe (pure invalidLink) use (present collections bearer)
    tooLarge = \case
        KnownLength declared -> declared > bodyLimit
        ChunkedBody -> False

------------------------------------------------------------------------
-- Request bodies
------------------------------------------------------------------------

-- | 160 KiB, which admits a title and URL at their input limits in four-byte characters, each percent-encoded.
bodyLimit :: Word64
bodyLimit = 160 * 1024

-- | Use the decoded form, or respond to a body that is chunked, does not have the declared length, or is undecodable.
withForm :: RequestBodyLength -> Eff es ByteString -> (ByteString -> Maybe form) -> (form -> Eff es Response) -> Eff es Response
withForm size nextChunk decode use = case size of
    ChunkedBody -> pure (pageResponse status411 BadRequestPage)
    KnownLength declared -> do
        body <- readDeclaredBody declared nextChunk
        maybe (pure badRequest) use (body >>= decode)

-- | Read the chunks of a whole body, or 'Nothing' if it is shorter than declared or as soon as it is longer.
readDeclaredBody :: Word64 -> Eff es ByteString -> Eff es (Maybe ByteString)
readDeclaredBody declared nextChunk = go 0 []
  where
    go size chunks = nextChunk >>= next size chunks
    next size chunks chunk
        | ByteString.null chunk = pure (if size == declared then Just (ByteString.concat (reverse chunks)) else Nothing)
        | size' > declared = pure Nothing
        | otherwise = go size' (chunk : chunks)
      where
        size' = size + fromIntegral (ByteString.length chunk)

------------------------------------------------------------------------
-- Responses
------------------------------------------------------------------------

-- | Respond to an outcome of a route or to its failure, and send the operator message for a failure that needs one.
respondWith :: (e <: es) => Yield Text e -> CollectionId -> (outcome -> Response) -> Either Failure outcome -> Eff es Response
respondWith messages collection result = \case
    Right outcome -> pure (result outcome)
    Left failure -> do
        let (message, response) = failureResult collection failure
        mapM_ (yield messages) message
        pure response

-- | The operator message, if any, and the response for a denial or a fault, which every route answers alike.
failureResult :: CollectionId -> Failure -> (Maybe Text, Response)
failureResult collection = \case
    Denied -> (Nothing, invalidLink)
    Fault Busy -> (Nothing, mapResponseHeaders (("Retry-After", "1") :) (pageResponse status503 BusyPage))
    Fault Corrupt -> serverError "has corrupt data"
    Fault Unavailable -> serverError "is unavailable"
  where
    serverError problem = (Just ("Collection " <> renderCollectionId collection <> " " <> problem <> "."), pageResponse status500 ServerErrorPage)

-- | The redirect to the first page of the list with the submission notice, or this page with the addition that was not applied.
submitResult :: Text -> Filter -> SubmitOutcome -> Response
submitResult bearer list = \case
    Submitted -> redirect ("/b/" <> bearer <> renderAdded list)
    SubmitRejected input content -> contentResponse (inputStatus input) bearer plainPage{extrasInput = input} content
  where
    inputStatus input
        | any (`elem` inputProblems input) [StoredUrl, FullCollection] = status409
        | otherwise = status422

-- | The redirect to the submitted view, or the response to an edit that was not applied.
changeResult :: Text -> View -> ChangeOutcome -> Response
changeResult bearer view = \case
    Changed -> redirect (listAddress bearer view)
    ChangeRejected rejected content -> contentResponse (rejectedStatus rejected) bearer plainPage{extrasRejected = Just rejected} content
    ChangeMalformed -> badRequest
  where
    rejectedStatus = \case
        RejectedTitle _ TitleInvalid -> status422
        RejectedTitle _ TitleStale -> status409
        StaleState _ -> status409

-- | The redirect to the submitted view, or to the deletion notice if the grant ended with its article.
deleteResult :: Text -> View -> Scope -> Response
deleteResult bearer view = \case
    WholeCollection _ -> redirect (listAddress bearer view)
    OneArticle _ _ -> redirect "/deleted"

-- | The page with the forms for links, or the page of a holder who gets none.
sharedResult :: Text -> View -> SharedContent -> Response
sharedResult bearer view = \case
    SharedContent grant shared -> htmlResponse status200 (renderSharePage bearer view grant shared)
    NothingToShare content -> contentResponse status200 bearer plainPage content

-- | The page with the new link, or the submitted view with the reason why there is none.
linkResult :: PublicOrigin -> Text -> View -> LinkOutcome -> Response
linkResult origin bearer view = \case
    LinkIssued grant name link -> htmlResponse status200 (renderLinkPage (returnAddress bearer view grant (shared (issuedGrant link))) (bearerUrl origin (issuedBearer link)) name link)
    LinkRejected problem content -> contentResponse status409 bearer plainPage{extrasLink = Just problem} content
  where
    shared granted = case viewScope granted of
        WholeCollection _ -> Nothing
        OneArticle _ identifier -> Just identifier

-- | A page of the list of links, or the page of a holder who may not see it.
linksResult :: Text -> Int -> LinksContent -> Response
linksResult bearer page = \case
    LinksContent grant links -> htmlResponse status200 (renderLinksPage bearer page grant links)
    NoLinksToShow content -> contentResponse status200 bearer plainPage content

-- | The page that deletes the collection, or the page of a holder who may not.
deletionResult :: Text -> DeletionContent -> Response
deletionResult = deletionResponse status200 False

-- | The redirect to the notice, or the same page again with a message.
collectionDeletionResult :: Text -> DeletionOutcome -> Response
collectionDeletionResult bearer = \case
    CollectionDeleted -> redirect "/deleted/collection"
    DeletionUnconfirmed content -> deletionResponse status422 True bearer content

deletionResponse :: Status -> Bool -> Text -> DeletionContent -> Response
deletionResponse status unconfirmed bearer = \case
    DeletionContent count -> htmlResponse status (renderDeletionPage bearer unconfirmed count)
    NothingToDelete content -> contentResponse status bearer plainPage content

invalidLink :: Response
invalidLink = pageResponse status404 InvalidLinkPage

-- | A redirect of a mutation to a root-relative path that the server generates.
redirect :: Text -> Response
redirect path = responseLBS status303 [(hLocation, encodeUtf8 path), (hContentLength, "0")] ""

badRequest :: Response
badRequest = pageResponse status400 BadRequestPage

-- | A fixed page with its content type and length, without the security headers.
pageResponse :: Status -> Page -> Response
pageResponse status = htmlResponse status . renderPage

-- | The page of a bearer with its content and extras.
contentResponse :: Status -> Text -> PageExtras -> PageContent -> Response
contentResponse status bearer extras (PageContent view articles) = htmlResponse status (renderBearerPage bearer extras view articles)

htmlResponse :: Status -> LazyByteString.LazyByteString -> Response
htmlResponse status body = responseLBS status headers body
  where
    headers =
        [ (hContentType, "text/html; charset=utf-8")
        , (hContentLength, Char8.pack (show (LazyByteString.length body)))
        ]
