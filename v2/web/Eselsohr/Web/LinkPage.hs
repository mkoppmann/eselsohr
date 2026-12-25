{- |
Module      : Eselsohr.Web.LinkPage
Description : The page that shows a new link

'renderLinkPage' renders the response to the request that issued a link, which is the only page that ever contains its URL.
The URL is the text and the target of a link, so a holder can copy it, or share it from a phone.

The page also shows what the link permits, so that a holder notices a wrong choice before passing it on.
The permissions, the scope, which the heading names, and the deadline, which can be earlier than requested, are those of the grant that the Store returned.
Only the name is the requested one, because the Store returns it only with the links below a grant.

A permission that allows nothing is missing in the list, and a sentence says so if reading would give it an effect.
'permitted' renders this list, and "Eselsohr.Web.LinksPage" uses it for a listed link too.
The name has a block of its own, since the effect of an unpaired control character in it ends only with a block.
-}
module Eselsohr.Web.LinkPage
    ( renderLinkPage
    , permitted
    ) where

import Control.Monad (unless)
import Data.ByteString.Lazy (LazyByteString)
import Data.Set qualified as Set
import Data.Text (Text)
import Eselsohr.Capability (Permission (..), Permissions, Scope (..))
import Eselsohr.Link (LinkName, renderLinkName)
import Eselsohr.Store (GrantView (..), IssuedLink (..))
import Eselsohr.Web.Html (document)
import Eselsohr.Web.Wording (Subject (..), expiration, permissionTexts, withoutReading)
import Lucid

-- | The page with the address of the holder’s own page, and the URL, the name, and the other properties of the new link.
renderLinkPage :: Text -> Text -> Maybe LinkName -> IssuedLink -> LazyByteString
renderLinkPage back url name (IssuedLink _ instant granted) = renderBS . document heading heading $ do
    div_ [class_ "notice"] $ do
        "Copy this link now. Eselsohr does not store it and cannot show it again."
        p_ (a_ [href_ url, rel_ "noreferrer noopener"] (toHtml url))
    permitted "Whoever has the link can" subject (viewPermissions granted)
    mapM_ (\deadline -> p_ [class_ "quiet"] ("The link " <> toHtml (expiration instant deadline) <> ".")) (viewExpiresAt granted)
    mapM_ (\chosen -> p_ [class_ "quiet"] "Its name:" >> p_ [lang_ "", dir_ "auto"] (toHtml (renderLinkName chosen))) name
    nav_ (a_ [href_ back] "Back to your page")
  where
    (subject, heading) = case viewScope granted of
        WholeCollection _ -> (TheCollection, "New link to the collection")
        OneArticle _ _ -> (TheArticle, "New link to one article")

-- | What a link with these permissions allows, after the beginning of this sentence.
permitted :: Html () -> Subject -> Permissions -> Html ()
permitted whoever subject permissions = do
    case permissionTexts subject permissions of
        [] -> p_ (whoever <> " do nothing with it.")
        texts -> do
            p_ whoever
            ul_ [class_ "plain"] (mapM_ (li_ . toHtml . snd) texts)
    unless (ReadArticles `Set.member` permissions) (mapM_ (p_ . toHtml) (withoutReading subject permissions))
