{- |
Module      : Eselsohr.Web.Html
Description : Document frame, common markup, and fixed pages

No t'Page' takes request data, so none can echo a bearer, a path, or submitted text.
'InvalidLinkPage' answers an unknown route, an unusable bearer, and a submission that the grant doesn’t permit, without saying which.
The two notices are for holders whose bearer ended with what they deleted.
'BusyOpeningPage' and 'FailedOpeningPage' answer the submission that opens a one-time link, because the link may be open already, and then only the same form leads to its new address.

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
    , hiddenField
    , checkbox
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
    | BusyOpeningPage
    | FailedOpeningPage
    deriving stock (Eq, Show, Enum, Bounded)

renderPage :: Page -> LazyByteString
renderPage =
    renderBS . \case
        InvalidLinkPage ->
            document "Link not valid" "Link not valid" $ do
                p_ "This link doesn’t lead to a collection. It may be mistyped, expired, or revoked, or what it led to was deleted."
                p_ "A one-time link stops working once someone opens it and gets a new address. If you have that address, use it. If not, tell the person who sent you the link."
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
        BusyOpeningPage ->
            layout "Busy" "The collection is busy. Reload this page in a moment and let the browser send the form again, because the link may be open already, and only this form leads to its new address."
        FailedOpeningPage ->
            layout "Server error" "The request could not be completed. Reload this page later and let the browser send the form again, because the link may be open already, and only this form leads to its new address."

layout :: Text -> Text -> Html ()
layout heading = document heading heading . p_ . toHtml

------------------------------------------------------------------------
-- Common markup
------------------------------------------------------------------------

-- | The frame of every page, which contains the stylesheet, so that no page needs a second request.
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

-- | The link at the end of every page of a bearer except the one that it leads to.
backLink :: Text -> Html ()
backLink address = nav_ (a_ [href_ address] "Back to your page")

-- | The position in a list with the links to the pages before and after this one, unless there is only one page.
pageLinks :: Html () -> Html () -> (Int -> Text) -> Int -> Int -> Html ()
pageLinks before after address page pages =
    when (pages > 1) . nav_ [class_ "pages", ariaLabel "Pages"] $ do
        when (page > 1) (a_ [href_ (address (page - 1)), rel_ "prev"] before)
        span_ (toHtml (position page pages))
        when (page < pages) (a_ [href_ (address (page + 1)), rel_ "next"] after)

pageTitle :: Text -> Int -> Int -> Text
pageTitle list page pages
    | pages > 1 = list <> ", " <> Text.toLower (position page pages)
    | otherwise = list

position :: Int -> Int -> Text
position page pages = "Page " <> Text.show page <> " of " <> Text.show pages

hiddenField :: Text -> Text -> Html ()
hiddenField name value = input_ [type_ "hidden", name_ name, value_ value]

-- | A checkbox that the server receives, unlike those that only the browser asks for.
checkbox :: [Attribute] -> Text -> Html ()
checkbox attributes text = label_ [class_ "choice"] $ do
    input_ (type_ "checkbox" : attributes)
    " " <> toHtml text

unknownLanguage :: [Attribute]
unknownLanguage = [lang_ "", dir_ "auto"]

describedBy :: [Text] -> [Attribute]
describedBy identifiers = [makeAttribute "aria-describedby" (Text.unwords identifiers) | not (null identifiers)]

-- | Marks a field whose value would be rejected again.
invalidValue :: Attribute
invalidValue = makeAttribute "aria-invalid" "true"

ariaLabel :: Text -> Attribute
ariaLabel = makeAttribute "aria-label"
