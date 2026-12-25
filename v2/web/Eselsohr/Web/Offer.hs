{- |
Module      : Eselsohr.Web.Offer
Description : What the pages offer the holder of a grant

These functions decide from the t'GrantView' of a grant which forms and links its holder sees.
"Eselsohr.Web.Handler" asks them again before it runs a submission, so no page offers a form whose submission would be denied.
They grant nothing, because the protected operation authorizes every submission itself.

Two of them decide about new links.
A page offers links of a scope if 'mayShare' allows it, while a request for a link only needs 'mayIssueLinks', which holds whenever 'mayShare' does.
'mayShare' is narrower, because it also leaves out links that could do something, but whose page would show nothing to do.
-}
module Eselsohr.Web.Offer
    ( -- * Articles
      mayAddArticles
    , mayChangeTitle
    , mayChangeTags
    , mayChangeReadState
    , mayDeleteArticle

      -- * Links
    , mayIssueLinks
    , mayInspectLinks
    , mayRevokeLinks
    , mayShare
    , shareable
    , ownScope

      -- * The collection
    , coversCollection
    , isOwner
    , mayDeleteCollection
    ) where

import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Eselsohr.Capability (Permission (..), Permissions, Scope (..))
import Eselsohr.Id (ArticleId)
import Eselsohr.Link (LinkScope (..))
import Eselsohr.Store (GrantView (..))
import Eselsohr.Web.Wording (Subject (..), effective, subjectOf)

------------------------------------------------------------------------
-- Articles
------------------------------------------------------------------------

-- | Whether the grant may add articles, which needs AddArticles on the whole collection.
mayAddArticles :: GrantView -> Bool
mayAddArticles view = AddArticles `Set.member` viewPermissions view && coversCollection view

-- | Whether the grant may change the title of the article, which needs ReadArticles and ChangeTitles on it.
mayChangeTitle :: GrantView -> ArticleId -> Bool
mayChangeTitle = mayEdit ChangeTitles

-- | Whether the grant may change the tags of the article, which needs ReadArticles and ChangeTags on it.
mayChangeTags :: GrantView -> ArticleId -> Bool
mayChangeTags = mayEdit ChangeTags

-- | Whether the grant may change the read state of the article, which needs ReadArticles and ChangeReadState on it.
mayChangeReadState :: GrantView -> ArticleId -> Bool
mayChangeReadState = mayEdit ChangeReadState

-- | Whether the grant may delete the article, which needs DeleteArticles on it, but not ReadArticles.
mayDeleteArticle :: GrantView -> ArticleId -> Bool
mayDeleteArticle = permitsOn [DeleteArticles]

mayEdit :: Permission -> GrantView -> ArticleId -> Bool
mayEdit permission = permitsOn [ReadArticles, permission]

-- | Whether the grant has all the permissions on the article.
permitsOn :: [Permission] -> GrantView -> ArticleId -> Bool
permitsOn permissions view article = all (`Set.member` viewPermissions view) permissions && covered
  where
    covered = case viewScope view of
        WholeCollection _ -> True
        OneArticle _ identifier -> identifier == article

------------------------------------------------------------------------
-- Links
------------------------------------------------------------------------

{- | Whether the grant may issue links, which needs Delegate; a description leaves it out for a grant at the last depth.
It also needs a permission that allows something besides, because no link below it could do anything otherwise, and useless links would only use up the places of others.
-}
mayIssueLinks :: GrantView -> Bool
mayIssueLinks view = Delegate `Set.member` effective (subjectOf (ownScope view)) (viewPermissions view)

-- | Whether the grant may see the links below it, which needs InspectLinks; a description leaves it out for a grant that can have none.
mayInspectLinks :: GrantView -> Bool
mayInspectLinks view = InspectLinks `Set.member` viewPermissions view

-- | Whether the grant may revoke links below it, which needs RevokeLinks; a description leaves it out for a grant that can have none.
mayRevokeLinks :: GrantView -> Bool
mayRevokeLinks view = RevokeLinks `Set.member` viewPermissions view

{- | The permissions that a link of this scope below the grant can have and that its holder could use on a page.
A link to the collection without ReadArticles shows no article that could be deleted.
-}
shareable :: GrantView -> LinkScope -> Permissions
shareable view scope = effective subject (if deletable then issuable else Set.delete DeleteArticles issuable)
  where
    issuable = viewIssuable view
    subject = subjectOf scope
    deletable = subject == TheArticle || ReadArticles `Set.member` issuable

-- | Whether the grant can issue a link of this scope that allows something.
mayShare :: GrantView -> LinkScope -> Bool
mayShare view = not . Set.null . shareable view

-- | The scope of a link that reaches as much as the grant.
ownScope :: GrantView -> LinkScope
ownScope view = case viewScope view of
    WholeCollection _ -> LinkToCollection
    OneArticle _ identifier -> LinkToArticle identifier

------------------------------------------------------------------------
-- The collection
------------------------------------------------------------------------

-- | Whether the grant is for the whole collection instead of one article.
coversCollection :: GrantView -> Bool
coversCollection view = case viewScope view of
    WholeCollection _ -> True
    OneArticle _ _ -> False

-- | Whether the grant is the owner’s, since every other grant expires.
isOwner :: GrantView -> Bool
isOwner = isNothing . viewExpiresAt

-- | Whether the grant may delete the whole collection, which only the owner’s may.
mayDeleteCollection :: GrantView -> Bool
mayDeleteCollection = isOwner
