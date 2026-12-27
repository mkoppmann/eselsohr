{- |
Module      : Eselsohr.Web.OpeningPage
Description : The page of a one-time link that nobody has opened

The page only has the form that opens the link, because a request for a page must never open it.
Applications show such a page to others as a preview, so it doesn’t say what the link permits, and 'renderOpeningPage' doesn’t learn it either.
-}
module Eselsohr.Web.OpeningPage (renderOpeningPage) where

import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Eselsohr.Link (OpeningValue, renderOpeningValue)
import Eselsohr.Store (DescribedUnopened (..))
import Eselsohr.Web.Html (document, hiddenField)
import Eselsohr.Web.Route (Action (..), actionPath)
import Eselsohr.Web.Wording (expiration)
import Lucid

-- | The page for the presented bearer, with a new value for its form.
renderOpeningPage :: Text -> DescribedUnopened -> OpeningValue -> LazyByteString
renderOpeningPage bearer (DescribedUnopened instant deadline) value = renderBS . document heading heading $ do
    p_ "This link works only once, and only the button below uses it up. The button leads to a new address, which you have to save, for example as a bookmark."
    p_ "If you are in a chat app, first open this page in the browser in which you want to use the new address."
    p_ [class_ "quiet"] ("This link " <> toHtml (expiration instant deadline) <> ", and so does the new address.")
    form_ [method_ "post", action_ (actionPath bearer OpenLink)] $ do
        hiddenField "opening" (renderOpeningValue value)
        button_ [class_ "main"] "Open the link"
  where
    heading = "One-time link"
