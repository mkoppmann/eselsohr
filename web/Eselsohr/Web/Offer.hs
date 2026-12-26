{- |
Module      : Eselsohr.Web.Offer
Description : What the pages offer the holder of a grant

The pages and "Eselsohr.Web.Handler" ask the same functions, so no page offers a form whose submission would be denied.
They grant nothing, because the protected operation authorizes every submission itself.

A page offers links of a scope if 'mayShare' allows it, while a request for a link only needs 'mayIssueLinks', which holds whenever 'mayShare' does.
'mayShare' also leaves out links that could do something, but whose page would show nothing to do.
-}
module Eselsohr.Web.Offer
    ( -- * Articles
      mayAddArticles
    , isUsedUp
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

      -- * What a link can do
    , Subject (..)
    , subjectOf
    , effective
    , aboutLinks

      -- * The collection
    , coversCollection
    , isOwner
    , mayDeleteCollection
    ) where

import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Eselsohr.Capability (Permission (..), Permissions, Scope (..))
import Eselsohr.Id (ArticleId)
import Eselsohr.Link (LinkScope (..))
import Eselsohr.Store (GrantView (..))
import Numeric.Natural (Natural)

------------------------------------------------------------------------
-- Articles
------------------------------------------------------------------------

mayAddArticles :: GrantView -> Bool
mayAddArticles view = AddArticles `Set.member` viewPermissions view && coversCollection view

-- | Whether no addition is left, which 'mayAddArticles' ignores, because the holder gets an explanation instead of a denial.
isUsedUp :: GrantView -> Bool
isUsedUp view = viewAdditionsLeft view == Just 0

mayChangeTitle :: GrantView -> ArticleId -> Bool
mayChangeTitle = mayEdit ChangeTitles

mayChangeTags :: GrantView -> ArticleId -> Bool
mayChangeTags = mayEdit ChangeTags

mayChangeReadState :: GrantView -> ArticleId -> Bool
mayChangeReadState = mayEdit ChangeReadState

-- | Doesn’t need ReadArticles.
mayDeleteArticle :: GrantView -> ArticleId -> Bool
mayDeleteArticle = permitsOn [DeleteArticles]

mayEdit :: Permission -> GrantView -> ArticleId -> Bool
mayEdit permission = permitsOn [ReadArticles, permission]

permitsOn :: [Permission] -> GrantView -> ArticleId -> Bool
permitsOn permissions view article = all (`Set.member` viewPermissions view) permissions && covered
  where
    covered = case viewScope view of
        WholeCollection _ -> True
        OneArticle _ identifier -> identifier == article

------------------------------------------------------------------------
-- Links
------------------------------------------------------------------------

{- | Whether a link below the grant could do something.
Useless links would only use up the places of others.
'viewIssuable' already leaves AddArticles out if the additions of the grant are limited.
-}
mayIssueLinks :: GrantView -> Bool
mayIssueLinks view = not . Set.null $ effective (subjectOf (ownScope view)) Nothing (viewIssuable view)

-- | A description leaves InspectLinks out for a grant that can have no links below it.
mayInspectLinks :: GrantView -> Bool
mayInspectLinks view = InspectLinks `Set.member` viewPermissions view

-- | A description leaves RevokeLinks out for a grant that can have no links below it.
mayRevokeLinks :: GrantView -> Bool
mayRevokeLinks view = RevokeLinks `Set.member` viewPermissions view

{- | The permissions that a link of this scope below the grant can have and that its holder could use on a page.
A link to the collection without ReadArticles shows no article that could be deleted.
-}
shareable :: GrantView -> LinkScope -> Permissions
shareable view scope = effective subject Nothing (if deletable then issuable else Set.delete DeleteArticles issuable)
  where
    issuable = viewIssuable view
    subject = subjectOf scope
    deletable = subject == TheArticle || ReadArticles `Set.member` issuable

mayShare :: GrantView -> LinkScope -> Bool
mayShare view = not . Set.null . shareable view

ownScope :: GrantView -> LinkScope
ownScope view = case viewScope view of
    WholeCollection _ -> LinkToCollection
    OneArticle _ identifier -> LinkToArticle identifier

------------------------------------------------------------------------
-- What a link can do
------------------------------------------------------------------------

-- | What a link is about.
data Subject = TheCollection | TheArticle
    deriving stock (Eq, Show)

subjectOf :: LinkScope -> Subject
subjectOf = \case
    LinkToCollection -> TheCollection
    LinkToArticle _ -> TheArticle

{- | The permissions among these that allow something in a link that has them all, and maybe a limit of additions.
'mayIssueLinks' uses this function too, so changing it also changes who is denied.
Those about links are missing if the further links could do nothing, for example because they can’t add articles below a link with a limit.
DeleteArticles always stays, because a request with an identifier from another link succeeds without ReadArticles.
-}
effective :: Subject -> Maybe Natural -> Permissions -> Permissions
effective subject additions permissions
    | Set.null passedOn = onArticles
    | otherwise = remaining
  where
    remaining = Set.filter allowsSomething permissions
    onArticles = remaining `Set.difference` aboutLinks
    passedOn = if isJust additions then Set.delete AddArticles onArticles else onArticles
    allowsSomething permission
        | permission == AddArticles = subject == TheCollection
        | permission `Set.member` changes = ReadArticles `Set.member` permissions
        | otherwise = True

aboutLinks :: Permissions
aboutLinks = Set.fromList [Delegate, InspectLinks, RevokeLinks]

changes :: Permissions
changes = Set.fromList [ChangeTitles, ChangeTags, ChangeReadState]

------------------------------------------------------------------------
-- The collection
------------------------------------------------------------------------

coversCollection :: GrantView -> Bool
coversCollection view = case viewScope view of
    WholeCollection _ -> True
    OneArticle _ _ -> False

-- | Whether the grant is the owner’s, since every other grant expires.
isOwner :: GrantView -> Bool
isOwner = isNothing . viewExpiresAt

mayDeleteCollection :: GrantView -> Bool
mayDeleteCollection = isOwner
