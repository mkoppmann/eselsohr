{- |
Module      : Eselsohr.Web.NewLinkPage
Description : The page that shows a new link

'renderNewLinkPage' renders the only page that ever contains the URL of a new link.
It also shows the name of the link, what it permits, and whether it is a one-time link, so that a holder notices a wrong choice before passing it on.
What it permits comes from the grant that the Store returned, whose deadline can be earlier than requested.

A link that only reads the collection has two addresses, one for its page and one for its feed.
The second one keeps the tag and the searched text of the list that the holder came from, although the link can read every article.
Until a one-time link is opened, no feed reader could use the second one, so it is missing then.

A permission that allows nothing is missing in the list, and a sentence says so if reading would give it an effect.
The name has a block of its own, since the effect of an unpaired control character in it ends only with a block.
-}
module Eselsohr.Web.NewLinkPage
    ( renderNewLinkPage
    , permitted
    ) where

import Control.Monad (unless, when)
import Data.ByteString.Lazy (LazyByteString)
import Data.Set qualified as Set
import Data.Text (Text)
import Eselsohr.Capability (Permission (..), Permissions, Scope (..))
import Eselsohr.Link (LinkRequest (..), renderLinkName)
import Eselsohr.Listing (Limits, noLimits)
import Eselsohr.Store (GrantSummary (..), IssuedLink (..))
import Eselsohr.Web.Html (backLink, document, unknownLanguage)
import Eselsohr.Web.Offer (Subject (..), hasFeed)
import Eselsohr.Web.Route (feedAt)
import Eselsohr.Web.View (renderLimits)
import Eselsohr.Web.Wording (expiration, permissionTexts, withoutReading)
import Lucid
import Numeric.Natural (Natural)

-- | The page with the address of the holder’s own page, the limits of the list that the holder came from, and the URL of the new link.
renderNewLinkPage :: Text -> Limits -> Text -> LinkRequest -> IssuedLink -> LazyByteString
renderNewLinkPage back limits url request (IssuedLink _ instant granted) = renderBS . document heading heading $ do
    div_ [class_ "notice"] $ do
        "Copy this link now. Eselsohr doesn’t store it and can’t show it again."
        when oneTime " Only the first person who opens it gets access, so don’t try it out here."
        if hasFeed granted && not oneTime
            then do
                p_ ("For a browser: " <> address url)
                p_ ("For a feed reader" <> (if limits == noLimits then ": " else ", with only the articles that match your search: ") <> address (feedAt url <> renderLimits limits))
            else p_ (address url)
    permitted (if oneTime then "Whoever opens the link can" else "Whoever has the link can") subject (summaryAdditionsLeft granted) (summaryPermissions granted)
    mapM_ (\deadline -> p_ [class_ "quiet"] ("The link " <> toHtml (expiration instant deadline) <> ".")) (summaryExpiresAt granted)
    mapM_ (\chosen -> p_ [class_ "quiet"] "Its name:" >> p_ unknownLanguage (toHtml (renderLinkName chosen))) (requestedName request)
    backLink back
  where
    oneTime = requestedOneTime request
    heading = (if oneTime then "New one-time link to " else "New link to ") <> target
    (subject, target) = case summaryScope granted of
        WholeCollection -> (TheCollection, "the collection")
        OneArticle _ -> (TheArticle, "one article")

-- | An address to copy, which is a link so that it can be shared from a phone, and opens in a new tab because this page is lost once the holder leaves it.
address :: Text -> Html ()
address url = a_ [href_ url, rel_ "noreferrer", target_ "_blank"] (toHtml url)

-- | What a link with these permissions and maybe a limit of additions allows, after the beginning of this sentence.
permitted :: Html () -> Subject -> Maybe Natural -> Permissions -> Html ()
permitted whoever subject additions permissions = do
    case permissionTexts subject additions permissions of
        [] -> p_ (whoever <> " do nothing with it.")
        texts -> do
            p_ whoever
            ul_ [class_ "plain"] (mapM_ (li_ . toHtml . snd) texts)
    unless (ReadArticles `Set.member` permissions) (mapM_ (p_ . toHtml) (withoutReading subject additions permissions))
