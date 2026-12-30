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
      mayReadArticles
    , mayAddArticles
    , isUsedUp
    , mayChangeTitle
    , mayChangeTags
    , mayChangeReadState
    , mayDeleteArticle
    , hasFeed

      -- * Links
    , mayIssueLinks
    , mayInspectLinks
    , mayRevokeLinks
    , mayShare
    , mayShareFeed
    , shareable

      -- * What a link can do
    , Subject (..)
    , subjectOf
    , useful
    , aboutLinks

      -- * The collection
    , coversCollection
    , isOwner
    , mayDeleteCollection
    , mayExportArticles
    , mayImportBookmarks
    ) where

import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Eselsohr.Capability (Permission (..), Permissions, Scope (..))
import Eselsohr.Id (ArticleId)
import Eselsohr.Store (GrantSummary (..))
import Numeric.Natural (Natural)

------------------------------------------------------------------------
-- Articles
------------------------------------------------------------------------

mayReadArticles :: GrantSummary -> Bool
mayReadArticles grant = ReadArticles `Set.member` summaryPermissions grant

mayAddArticles :: GrantSummary -> Bool
mayAddArticles grant = AddArticles `Set.member` summaryPermissions grant && coversCollection grant

-- | Whether no addition is left, which 'mayAddArticles' ignores, because the holder gets an explanation instead of a denial.
isUsedUp :: GrantSummary -> Bool
isUsedUp grant = summaryAdditionsLeft grant == Just 0

mayChangeTitle :: GrantSummary -> ArticleId -> Bool
mayChangeTitle = mayEdit ChangeTitles

mayChangeTags :: GrantSummary -> ArticleId -> Bool
mayChangeTags = mayEdit ChangeTags

mayChangeReadState :: GrantSummary -> ArticleId -> Bool
mayChangeReadState = mayEdit ChangeReadState

-- | Doesn’t need ReadArticles.
mayDeleteArticle :: GrantSummary -> ArticleId -> Bool
mayDeleteArticle = permitsOn [DeleteArticles]

{- | Whether the link has a feed, which needs one that reads the whole collection and does nothing else.
A feed reader stores the address, often on the server of somebody else, so it must not get any other permission.
-}
hasFeed :: GrantSummary -> Bool
hasFeed grant = coversCollection grant && summaryPermissions grant == Set.singleton ReadArticles

mayEdit :: Permission -> GrantSummary -> ArticleId -> Bool
mayEdit permission = permitsOn [ReadArticles, permission]

permitsOn :: [Permission] -> GrantSummary -> ArticleId -> Bool
permitsOn permissions grant article = all (`Set.member` summaryPermissions grant) permissions && covered
  where
    covered = case summaryScope grant of
        WholeCollection -> True
        OneArticle identifier -> identifier == article

------------------------------------------------------------------------
-- Links
------------------------------------------------------------------------

{- | Whether a link below the grant could do something.
Useless links would only use up the places of others.
'summaryIssuable' already leaves AddArticles out if the additions of the grant are limited.
-}
mayIssueLinks :: GrantSummary -> Bool
mayIssueLinks grant = not . Set.null $ useful (subjectOf (summaryScope grant)) Nothing (summaryIssuable grant)

-- | A description leaves InspectLinks out for a grant that can have no links below it.
mayInspectLinks :: GrantSummary -> Bool
mayInspectLinks grant = InspectLinks `Set.member` summaryPermissions grant

-- | A description leaves RevokeLinks out for a grant that can have no links below it.
mayRevokeLinks :: GrantSummary -> Bool
mayRevokeLinks grant = RevokeLinks `Set.member` summaryPermissions grant

{- | The permissions that a link of this scope below the grant can have and that its holder could use on a page.
A link to the collection without ReadArticles shows no article that could be deleted.
-}
shareable :: GrantSummary -> Scope -> Permissions
shareable grant scope = useful subject Nothing (if deletable then issuable else Set.delete DeleteArticles issuable)
  where
    issuable = summaryIssuable grant
    subject = subjectOf scope
    deletable = subject == TheArticle || ReadArticles `Set.member` issuable

mayShare :: GrantSummary -> Scope -> Bool
mayShare grant = not . Set.null . shareable grant

-- | Whether a link below the grant can have a feed.
mayShareFeed :: GrantSummary -> Bool
mayShareFeed grant = coversCollection grant && ReadArticles `Set.member` summaryIssuable grant

------------------------------------------------------------------------
-- What a link can do
------------------------------------------------------------------------

-- | What a link is about.
data Subject = TheCollection | TheArticle
    deriving stock (Eq, Show)

subjectOf :: Scope -> Subject
subjectOf = \case
    WholeCollection -> TheCollection
    OneArticle _ -> TheArticle

{- | The permissions among these that allow something in a link that has them all, and maybe a limit of additions.
'mayIssueLinks' uses this function too, so changing it also changes who is denied.
Those about links are missing if the further links could do nothing, for example because they can’t add articles below a link with a limit.
DeleteArticles always stays, because a request with an identifier from another link succeeds without ReadArticles.
-}
useful :: Subject -> Maybe Natural -> Permissions -> Permissions
useful subject additions permissions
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

coversCollection :: GrantSummary -> Bool
coversCollection grant = case summaryScope grant of
    WholeCollection -> True
    OneArticle _ -> False

-- | Whether the grant is the owner’s, since every other grant expires.
isOwner :: GrantSummary -> Bool
isOwner = isNothing . summaryExpiresAt

mayDeleteCollection :: GrantSummary -> Bool
mayDeleteCollection = isOwner

mayExportArticles :: GrantSummary -> Bool
mayExportArticles grant = mayReadArticles grant && coversCollection grant

-- | Unlike 'mayAddArticles', this asks for a grant without a limit of additions.
mayImportBookmarks :: GrantSummary -> Bool
mayImportBookmarks grant = all (`Set.member` summaryPermissions grant) [ReadArticles, AddArticles, ChangeTags, ChangeReadState] && coversCollection grant && isNothing (summaryAdditionsLeft grant)
