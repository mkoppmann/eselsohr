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

      -- * Places in a list
    , articlePlace
    , articleAnchor
    ) where

import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Capability (Permission (..))
import Eselsohr.Id (ArticleId, renderArticleId)
import Eselsohr.Listing (View)
import Eselsohr.Store (GrantSummary (..))
import Eselsohr.Web.Offer (coversCollection)
import Eselsohr.Web.Route (Action (..), actionPath, bearerPath)
import Eselsohr.Web.View (renderView)

listAddress :: Text -> View -> Text
listAddress bearer view = bearerPath bearer <> renderView view

articleAddress :: Text -> View -> ArticleId -> Text
articleAddress bearer view identifier = bearerPath bearer <> articlePlace view identifier

-- | The way back to a view and, if it is a list, to the place of this article.
returnAddress :: Text -> View -> GrantSummary -> Maybe ArticleId -> Text
returnAddress bearer view grant = \case
    Just identifier | ReadArticles `Set.member` summaryPermissions grant && coversCollection grant -> articleAddress bearer view identifier
    _ -> listAddress bearer view

-- | A page of the list of links.
linksAddress :: Text -> Int -> Text
linksAddress bearer page = actionPath bearer RevokeLink <> (if page > 1 then "?page=" <> Text.show page else "")

------------------------------------------------------------------------
-- Places in a list
------------------------------------------------------------------------

-- | The query and the fragment that lead to an article, also in the action of a form, because browsers keep the fragment when a redirect has none.
articlePlace :: View -> ArticleId -> Text
articlePlace view identifier = renderView view <> "#" <> articleAnchor identifier

-- | The last digits of the identifier, which tell the articles of a page apart and are short, because each article repeats them.
articleAnchor :: ArticleId -> Text
articleAnchor = Text.takeEnd 12 . renderArticleId
