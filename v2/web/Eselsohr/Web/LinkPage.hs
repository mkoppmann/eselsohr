{- |
Module      : Eselsohr.Web.LinkPage
Description : The page that shows a new link

'renderLinkPage' renders the response to the request that issued a link, which is the only page that ever contains its URL.
The URL is the text and the target of a link, so a holder can copy it, or share it from a phone.
The page also shows the deadline of the new link, which can be earlier than requested, and leads back to the page of the presenting link.
-}
module Eselsohr.Web.LinkPage (renderLinkPage) where

import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Data.Time (UTCTime)
import Eselsohr.Web.Html (document)
import Eselsohr.Web.Page (renderDeadline)
import Lucid

-- | The page with the address of the holder’s own page, and the URL and the deadline of the new link.
renderLinkPage :: Text -> Text -> Maybe UTCTime -> LazyByteString
renderLinkPage back url deadline = renderBS . document "New link" "New link" $ do
    div_ [class_ "notice"] $ do
        "Copy this link now. Eselsohr does not store it and cannot show it again."
        p_ (a_ [href_ url, rel_ "noreferrer noopener"] (toHtml url))
    mapM_ (\end -> p_ [class_ "quiet"] ("It expires on " <> toHtml (renderDeadline end) <> ".")) deadline
    nav_ (a_ [href_ back] "Back to your page")
