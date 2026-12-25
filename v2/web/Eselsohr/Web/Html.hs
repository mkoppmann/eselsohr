{- |
Module      : Eselsohr.Web.Html
Description : Fixed pages of the web interface

'renderPage' renders each t'Page' as a complete HTML document with fixed text.
No page takes request data, so none can echo a bearer, a path, or submitted text.
'document' wraps a title, a heading, and a body in the same document frame, for pages built from stored data.
The frame declares the language of the interface, English, and contains the stylesheet of "Eselsohr.Web.Style", so a page needs no second request.

'InvalidLinkPage' answers every request that matches no route or presents an unusable bearer, whatever the reason.
'DeletionNoticePage' and 'CollectionDeletionNoticePage' need no bearer: a holder whose link was limited to an article lands on the first after deleting it, and the owner of a collection on the second.
The error pages answer malformed requests, oversized bodies, a busy collection, and server failures.
-}
module Eselsohr.Web.Html
    ( Page (..)
    , renderPage
    , document
    ) where

import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Eselsohr.Web.Style (stylesheet)
import Lucid

data Page
    = InvalidLinkPage
    | DeletionNoticePage
    | CollectionDeletionNoticePage
    | BadRequestPage
    | BodyTooLargePage
    | BusyPage
    | ServerErrorPage
    deriving stock (Eq, Show, Enum, Bounded)

renderPage :: Page -> LazyByteString
renderPage =
    renderBS . \case
        InvalidLinkPage ->
            layout "Link not valid" "This link does not lead to a collection. It may be mistyped, expired, or revoked, or what it led to was deleted."
        DeletionNoticePage ->
            layout "Article deleted" "The article was deleted. The link you used was limited to this article and no longer works."
        CollectionDeletionNoticePage ->
            layout "Collection deleted" "The collection was deleted with all its articles, and its links no longer work. Backups of the server can still contain it."
        BadRequestPage ->
            layout "Bad request" "The server could not understand the request."
        BodyTooLargePage ->
            layout "Request too large" "The submitted form is larger than the server accepts."
        BusyPage ->
            layout "Busy" "The collection is busy. Please try again in a moment."
        ServerErrorPage ->
            layout "Server error" "The request could not be completed. Please try again later."

layout :: Text -> Text -> Html ()
layout heading = document heading heading . p_ . toHtml

-- | A complete document with a title, its first heading, and its content.
document :: Text -> Text -> Html () -> Html ()
document title heading content = do
    doctype_
    html_ [lang_ "en"] $ do
        head_ $ do
            meta_ [charset_ "utf-8"]
            meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
            title_ (toHtml title <> " - Eselsohr")
            style_ stylesheet
        body_ $ do
            header_ "Eselsohr"
            main_ $ do
                h1_ (toHtml heading)
                content
