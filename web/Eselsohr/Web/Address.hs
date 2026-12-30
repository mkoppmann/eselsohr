{- |
Module      : Eselsohr.Web.Address
Description : The addresses that several pages of a bearer use

They are built from the text of the presented bearer, a t'View', and identifiers, so nothing else that someone submitted gets into them.
-}
module Eselsohr.Web.Address
    ( listAddress
    , articleAddress
    , returnAddress
    , linksAddress
    , feedAddress
    , sharingAddress

      -- * Places in a list
    , articlePlace
    , articleAnchor
    ) where

import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Id (ArticleId, renderArticleId)
import Eselsohr.Listing (Limits, View)
import Eselsohr.Store (GrantSummary)
import Eselsohr.Web.Offer (coversCollection, mayReadArticles)
import Eselsohr.Web.Route (Action (..), actionPath, bearerPath, feedAt)
import Eselsohr.Web.View (Revoked, renderLimits, renderLinksQuery, renderShared, renderView)

listAddress :: Text -> View -> Text
listAddress bearer view = bearerPath bearer <> renderView view

articleAddress :: Text -> View -> ArticleId -> Text
articleAddress bearer view identifier = bearerPath bearer <> articlePlace view identifier

-- | The way back to a view and, if it is a list, to the place of this article.
returnAddress :: Text -> View -> GrantSummary -> Maybe ArticleId -> Text
returnAddress bearer view grant = \case
    Just identifier | mayReadArticles grant && coversCollection grant -> articleAddress bearer view identifier
    _ -> listAddress bearer view

-- | A page of the list of links, maybe with the notice about a revoked one.
linksAddress :: Text -> Maybe Revoked -> Int -> Text
linksAddress bearer revoked page = actionPath bearer RevokeLink <> renderLinksQuery revoked page

-- | The feed of the articles within these limits.
feedAddress :: Text -> Limits -> Text
feedAddress bearer limits = feedAt (bearerPath bearer) <> renderLimits limits

-- | The page with the forms for links, about the collection or an article, which keeps the view for the way back.
sharingAddress :: Text -> View -> Maybe ArticleId -> Text
sharingAddress bearer view article = actionPath bearer IssueLink <> renderShared view article

------------------------------------------------------------------------
-- Places in a list
------------------------------------------------------------------------

-- | The query and the fragment that lead to an article, also in the action of a form, because browsers keep the fragment when a redirect has none.
articlePlace :: View -> ArticleId -> Text
articlePlace view identifier = renderView view <> "#" <> articleAnchor identifier

-- | The last digits of the identifier, which tell the articles of a page apart and are short, because each article repeats them.
articleAnchor :: ArticleId -> Text
articleAnchor = Text.takeEnd 12 . renderArticleId
