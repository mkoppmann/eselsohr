{- |
Module      : Eselsohr.Web.Html
Description : Document frame, common markup, and fixed pages

'renderPage' renders each t'Page' as a complete HTML document with fixed text.
No t'Page' takes request data, so none can echo a bearer, a path, or submitted text.
'document' wraps a title, a heading, and a body in the same document frame, for pages built from stored data.
The frame declares the language of the interface, English, and contains the stylesheet of "Eselsohr.Web.Style", so a page needs no second request.

'InvalidLinkPage' answers every request that matches no route or presents an unusable bearer, whatever the reason.
'DeletionNoticePage' and 'CollectionDeletionNoticePage' need no bearer: a holder whose link was limited to an article lands on the first after deleting it, and the owner of a collection on the second.
The error pages answer malformed requests, oversized bodies, a busy collection, and server failures.

The other functions render what several pages have in common.
Nobody records the language or the direction of a title or of the name of a link, so every element that shows one has the attributes of 'unknownLanguage'.
-}
module Eselsohr.Web.Html
    ( -- * Fixed pages
      Page (..)
    , renderPage

      -- * Common markup
    , document
    , backLink
    , pageLinks
    , pageTitle
    , unknownLanguage
    , describedBy
    , invalidValue
    , ariaLabel
    ) where

import Control.Monad (when)
import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Web.Style (stylesheet)
import Lucid
import Lucid.Base (makeAttribute)

------------------------------------------------------------------------
-- Fixed pages
------------------------------------------------------------------------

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

------------------------------------------------------------------------
-- Common markup
------------------------------------------------------------------------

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

-- | The link at the end of every page of a bearer except its own, with the address of that page.
backLink :: Text -> Html ()
backLink address = nav_ (a_ [href_ address] "Back to your page")

-- | The position in a list and the links to the pages before and after this one, with their texts and addresses, unless there is only one page.
pageLinks :: Html () -> Html () -> (Int -> Text) -> Int -> Int -> Html ()
pageLinks before after address page pages =
    when (pages > 1) . nav_ [class_ "pages", ariaLabel "Pages"] $ do
        when (page > 1) (a_ [href_ (address (page - 1)), rel_ "prev"] before)
        span_ (toHtml (position page pages))
        when (page < pages) (a_ [href_ (address (page + 1)), rel_ "next"] after)

-- | The title of a page of a list, with the number of the page if there are more.
pageTitle :: Text -> Int -> Int -> Text
pageTitle list page pages
    | pages > 1 = list <> ", " <> Text.toLower (position page pages)
    | otherwise = list

position :: Int -> Int -> Text
position page pages = "Page " <> Text.show page <> " of " <> Text.show pages

-- | Declares the language and the direction of a title or a name as unknown.
unknownLanguage :: [Attribute]
unknownLanguage = [lang_ "", dir_ "auto"]

-- | Refer to the elements that describe this one, if there are any.
describedBy :: [Text] -> [Attribute]
describedBy identifiers = [makeAttribute "aria-describedby" (Text.unwords identifiers) | not (null identifiers)]

-- | Marks a field whose value would be rejected again.
invalidValue :: Attribute
invalidValue = makeAttribute "aria-invalid" "true"

ariaLabel :: Text -> Attribute
ariaLabel = makeAttribute "aria-label"
