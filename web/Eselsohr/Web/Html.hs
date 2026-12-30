{- |
Module      : Eselsohr.Web.Html
Description : Markup that several pages share

Nobody records the language or the direction of a title or of the name of a link, so every element that shows one has the attributes of 'unknownLanguage'.
-}
module Eselsohr.Web.Html
    ( -- * The frame of a page
      document
    , documentWithFeed
    , backLink
    , pageLinks
    , pageTitle

      -- * Fields
    , hiddenField
    , hiddenView
    , textField
    , titleField
    , invalidTitleText
    , checkbox

      -- * Text and attributes
    , isolated
    , unknownLanguage
    , describedBy
    , invalidValue
    , ariaLabel
    ) where

import Control.Monad (forM_, when)
import Data.Foldable (fold)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Listing (View)
import Eselsohr.Web.Style (stylesheet)
import Eselsohr.Web.View (viewFields)
import Lucid
import Lucid.Base (makeAttribute)

------------------------------------------------------------------------
-- The frame of a page
------------------------------------------------------------------------

-- | The frame of every page, which contains the stylesheet, so that no page needs a second request.
document :: Text -> Text -> Html () -> Html ()
document = documentWithFeed Nothing

-- | The same with the address of a feed, which feed readers find when they get the address of the page.
documentWithFeed :: Maybe Text -> Text -> Text -> Html () -> Html ()
documentWithFeed feed title heading content = do
    doctype_
    html_ [lang_ "en"] $ do
        head_ $ do
            meta_ [charset_ "utf-8"]
            meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
            title_ (toHtml title <> " - Eselsohr")
            mapM_ (\address -> link_ [rel_ "alternate", type_ "application/atom+xml", href_ address]) feed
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

------------------------------------------------------------------------
-- Fields
------------------------------------------------------------------------

hiddenField :: Text -> Text -> Html ()
hiddenField name value = input_ [type_ "hidden", name_ name, value_ value]

hiddenView :: View -> Html ()
hiddenView view = forM_ (viewFields view) $ \(name, value) -> hiddenField name (fold value)

{- | A text field, which is marked as invalid if there is a message about its submitted value.
The message gets the first identifier, and the field refers to it and to the elements with the other identifiers.
-}
textField :: Text -> Maybe (Html ()) -> [Text] -> Html () -> [Attribute] -> Html ()
textField problem message context label attributes = do
    mapM_ (div_ [id_ problem, class_ "error"]) message
    label_ $ do
        label
        " "
        input_ (attributes <> [invalidValue | isJust message] <> describedBy ([problem | isJust message] <> context))

titleField :: Text -> [Attribute]
titleField title = [name_ "title"] <> unknownLanguage <> [maxlength_ "4096", value_ title]

invalidTitleText :: Html ()
invalidTitleText = "The title must contain text, at most 500 characters once spaces are joined, and no control characters."

-- | A checkbox that the server receives, unlike those that only the browser asks for.
checkbox :: [Attribute] -> Text -> Html ()
checkbox attributes text = label_ [class_ "choice"] $ do
    input_ (type_ "checkbox" : attributes)
    " " <> toHtml text

------------------------------------------------------------------------
-- Text and attributes
------------------------------------------------------------------------

-- | Text whose direction the stylesheet keeps from the text around it.
isolated :: Text -> Html ()
isolated text = term "bdi" [lang_ ""] (toHtml text)

unknownLanguage :: [Attribute]
unknownLanguage = [lang_ "", dir_ "auto"]

describedBy :: [Text] -> [Attribute]
describedBy identifiers = [makeAttribute "aria-describedby" (Text.unwords identifiers) | not (null identifiers)]

-- | Marks a field whose value would be rejected again.
invalidValue :: Attribute
invalidValue = makeAttribute "aria-invalid" "true"

ariaLabel :: Text -> Attribute
ariaLabel = makeAttribute "aria-label"
