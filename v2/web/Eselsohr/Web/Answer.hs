{- |
Module      : Eselsohr.Web.Answer
Description : Answering a request with the capabilities of its bearer

'answer' answers one request of the routes of "Eselsohr.Web.Route".
It receives the collections of a host, a stream for operator messages, and the action that reads the next chunk of the request body, and performs no other IO.
It serves the deletion notice, the page of each bearer, and the submissions of the add, title, read-state, and deletion forms.
Bearer routes pass the presented text to 'present', which rejects text that is not a well-formed bearer before any file is opened.

A bearer page comes from 'showPage' of "Eselsohr.Web.Handler", which receives only the two readers of the presented bearer and so can’t write, and is rendered with "Eselsohr.Web.Page".
The @added@ query flag adds the fixed submission notice, and other query parameters are ignored.

Submissions are read and decoded with "Eselsohr.Web.Form" before any Store call; an undecodable body gives 400.

An addition runs 'submitArticle' and redirects with 303 to @/b/\<bearer\>?added@, for a grant without ReadArticles also if the collection already contains the URL.
A grant with ReadArticles receives 409 for such a URL, and invalid input gives 422, both with the page, the submitted values, and a message for each problem.

A title edit runs 'submitTitle' and redirects with 303 to @/b/\<bearer\>@.
An invalid title gives 422 and a stale edit 409, both with the page and the submitted title, or with a notice when the article no longer exists.
A read-state edit runs 'submitState' and answers like a title edit that is applied or stale, but has no text to show again.

A decodable submission that the grant doesn’t permit receives the invalid-link page, whether its values are valid or not.

A deletion runs 'submitDeletion' and redirects with 303 to @/b/\<bearer\>@, the same for a stored and a missing article.
If the scope of the grant is the article, the deletion also removed the grant, so it redirects to the deletion notice at @/deleted@ instead.

A denial gives the invalid-link page; a busy collection gives 503 with @Retry-After: 1@; corrupt or unavailable storage gives the error page with 500 and an operator message naming the fault and the collection identifier, never the bearer.
HEAD requests route like GET, and Warp sends their headers without a body.

A request that declares a body longer than 'bodyLimit' receives the too-large page with 413 before routing.
A form with a chunked body gives 411, because Warp reports the end of such a body even when the connection closed before the last chunk.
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
import Eselsohr.Id (CollectionId, renderCollectionId)
import Eselsohr.Store (StoreFault (..))
import Eselsohr.Store.Runtime (Collections, Presented (..), present)
import Eselsohr.Web.Form (AddInput (..), FieldProblem (..), RejectedEdit (..), TitleProblem (..), decodeAddForm, decodeDeleteForm, decodeStateForm, decodeTitleForm)
import Eselsohr.Web.Handler (ChangeOutcome (..), DeleteOutcome (..), PageOutcome (..), SubmitOutcome (..), showPage, submitArticle, submitDeletion, submitState, submitTitle)
import Eselsohr.Web.Html (Page (..), renderPage)
import Eselsohr.Web.Page (PageExtras (..), plainPage, renderBearerPage)
import Eselsohr.Web.Route (Action (..), Route (..), route)
import Network.HTTP.Types
import Network.Wai (Request, RequestBodyLength (..), Response, mapResponseHeaders, pathInfo, queryString, requestBodyLength, requestMethod, responseLBS)

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

-- | Answer a request, whose body is read only with the given action.
answer :: (e1 <: es, e2 <: es) => Collections e1 -> Yield Text e2 -> Eff es ByteString -> Request -> Eff es Response
answer collections messages nextChunk request
    | tooLarge size = pure (pageResponse status413 BodyTooLargePage)
    | otherwise = case route (requestMethod request) (pathInfo request) of
        Just DeletionNotice -> pure (pageResponse status200 DeletionNoticePage)
        Just (BearerPage bearer) -> withPresented bearer $ \(Presented collection grants reader _) ->
            showPage grants reader >>= respondWith messages . pageResult collection bearer (extrasFor request)
        Just (BearerAction bearer AddArticle) -> withPresented bearer $ \(Presented collection grants reader writer) ->
            withForm size nextChunk decodeAddForm $ \(url, title) ->
                submitArticle grants reader writer url title >>= respondWith messages . submitResult collection bearer
        Just (BearerAction bearer ChangeTitle) -> withPresented bearer $ \(Presented collection grants reader writer) ->
            withForm size nextChunk decodeTitleForm $
                submitTitle grants reader writer >=> respondWith messages . changeResult collection bearer
        Just (BearerAction bearer ChangeReadState) -> withPresented bearer $ \(Presented collection grants reader writer) ->
            withForm size nextChunk decodeStateForm $
                submitState grants reader writer >=> respondWith messages . changeResult collection bearer
        Just (BearerAction bearer DeleteArticle) -> withPresented bearer $ \(Presented collection grants _ writer) ->
            withForm size nextChunk decodeDeleteForm $
                submitDeletion grants writer >=> respondWith messages . deleteResult collection bearer
        Nothing -> pure invalidLink
  where
    size = requestBodyLength request
    withPresented bearer use = maybe (pure invalidLink) use (present collections bearer)
    tooLarge = \case
        KnownLength declared -> declared > bodyLimit
        ChunkedBody -> False

-- | The submission notice appears when the query names the @added@ flag.
extrasFor :: Request -> PageExtras
extrasFor request = plainPage{extrasSubmitted = any ((== "added") . fst) (queryString request)}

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

respondWith :: (e <: es) => Yield Text e -> (Maybe Text, Response) -> Eff es Response
respondWith messages (message, response) = mapM_ (yield messages) message >> pure response

-- | The operator message, if any, and the response for a page outcome.
pageResult :: CollectionId -> Text -> PageExtras -> PageOutcome -> (Maybe Text, Response)
pageResult collection bearer extras = \case
    PageShown view articles -> (Nothing, htmlResponse status200 (renderBearerPage bearer extras view articles))
    PageDenied -> (Nothing, invalidLink)
    PageFault fault -> faultResult collection fault

-- | The redirect to the page with the submission notice, or the response to an addition that was not applied.
submitResult :: CollectionId -> Text -> SubmitOutcome -> (Maybe Text, Response)
submitResult collection bearer = \case
    Submitted -> (Nothing, redirect ("/b/" <> bearer <> "?added"))
    SubmitRejected input (PageShown view articles) -> (Nothing, htmlResponse (inputStatus input) (renderBearerPage bearer plainPage{extrasInput = input} view articles))
    SubmitRejected _ outcome -> pageResult collection bearer plainPage outcome
    SubmitDenied -> (Nothing, invalidLink)
    SubmitFault fault -> faultResult collection fault
  where
    inputStatus input
        | StoredUrl `elem` inputProblems input = status409
        | otherwise = status422

-- | The redirect to the page, or the response to an edit that was not applied.
changeResult :: CollectionId -> Text -> ChangeOutcome -> (Maybe Text, Response)
changeResult collection bearer = \case
    Changed -> (Nothing, redirect ("/b/" <> bearer))
    ChangeRejected rejected (PageShown view articles) -> (Nothing, htmlResponse (rejectedStatus rejected) (renderBearerPage bearer plainPage{extrasRejected = Just rejected} view articles))
    ChangeRejected _ outcome -> pageResult collection bearer plainPage outcome
    ChangeDenied -> (Nothing, invalidLink)
    ChangeMalformed -> (Nothing, badRequest)
    ChangeFault fault -> faultResult collection fault
  where
    rejectedStatus = \case
        RejectedTitle _ TitleInvalid -> status422
        RejectedTitle _ TitleStale -> status409
        StaleState _ -> status409

-- | The redirect to the page, or to the deletion notice if the grant ended with its article, or the response to a failed deletion.
deleteResult :: CollectionId -> Text -> DeleteOutcome -> (Maybe Text, Response)
deleteResult collection bearer = \case
    Deleted (WholeCollection _) -> (Nothing, redirect ("/b/" <> bearer))
    Deleted (OneArticle _ _) -> (Nothing, redirect "/deleted")
    DeleteDenied -> (Nothing, invalidLink)
    DeleteFault fault -> faultResult collection fault

faultResult :: CollectionId -> StoreFault -> (Maybe Text, Response)
faultResult collection = \case
    Busy -> (Nothing, mapResponseHeaders (("Retry-After", "1") :) (pageResponse status503 BusyPage))
    Corrupt -> (Just (faultMessage "has corrupt data"), pageResponse status500 ServerErrorPage)
    Unavailable -> (Just (faultMessage "is unavailable"), pageResponse status500 ServerErrorPage)
  where
    faultMessage problem = "Collection " <> renderCollectionId collection <> " " <> problem <> "."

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

htmlResponse :: Status -> LazyByteString.LazyByteString -> Response
htmlResponse status body = responseLBS status headers body
  where
    headers =
        [ (hContentType, "text/html; charset=utf-8")
        , (hContentLength, Char8.pack (show (LazyByteString.length body)))
        ]
