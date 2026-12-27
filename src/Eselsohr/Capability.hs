{- |
Module      : Eselsohr.Capability
Description : Grant permissions, delegation limits, and ancestry validation

'validateChain' checks the path from a grant to its root: every grant passes on at most what it has itself, and none has expired.
'validateGrantStructure' checks the same path but allows expired grants, because the management of links needs them.

A grant can hold permissions that it can’t use: Delegate, InspectLinks, and RevokeLinks are about the links below a grant, and a grant without Delegate or at the last depth has none.
'effectivePermissions' and 'issuablePermissions' leave these three out in this case, for describing a grant to its holder, but no other useless ones, such as AddArticles for a single article.
The operation policy also uses the first one to decide whether the grant can inspect or revoke links at all, while validation and all other decisions look at the held permissions.
But a grant whose additions are limited can’t pass on AddArticles, because its child could add more.
None of this tells whether the grant is 'Unopened', in which case the operation policy denies almost everything, or whether it can still add an article.
-}
module Eselsohr.Capability
    ( -- * Permissions and scopes
      Permission (..)
    , Permissions
    , allPermissions
    , Scope (..)
    , scopeCollection
    , scopeSubsetOf

      -- * Delegation
    , GrantSnapshot (..)
    , OneTime (..)
    , isUnopened
    , maxDelegationDepth
    , maxAdditions
    , rootGrant
    , hasValidShape
    , effectivePermissions
    , issuablePermissions

      -- * Grant chains
    , ValidChain
    , chainGrants
    , chainCheckedAt
    , ChainError (..)
    , AttenuationError (..)
    , validateChain
    , validateGrantStructure
    ) where

import Control.Monad (zipWithM_)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Time (UTCTime)
import Eselsohr.Id (ArticleId, CapabilityId, CollectionId)
import Numeric.Natural (Natural)

------------------------------------------------------------------------
-- Permissions and scopes
------------------------------------------------------------------------

data Permission
    = ReadArticles
    | AddArticles
    | ChangeTitles
    | ChangeTags
    | ChangeReadState
    | DeleteArticles
    | Delegate
    | InspectLinks
    | RevokeLinks
    deriving stock (Eq, Ord, Enum, Bounded, Show)

type Permissions = Set Permission

allPermissions :: Permissions
allPermissions = Set.fromList [minBound .. maxBound]

data Scope
    = WholeCollection CollectionId
    | OneArticle CollectionId ArticleId
    deriving stock (Eq, Show)

scopeCollection :: Scope -> CollectionId
scopeCollection = \case
    WholeCollection collection -> collection
    OneArticle collection _ -> collection

scopeSubsetOf :: Scope -> Scope -> Bool
scopeSubsetOf (WholeCollection candidate) (WholeCollection parent) = candidate == parent
scopeSubsetOf (OneArticle candidate _) (WholeCollection parent) = candidate == parent
scopeSubsetOf (WholeCollection _) (OneArticle _ _) = False
scopeSubsetOf (OneArticle candidate article) (OneArticle parent parentArticle) =
    candidate == parent && article == parentArticle

------------------------------------------------------------------------
-- Delegation
------------------------------------------------------------------------

-- | Unvalidated fields of a grant.
data GrantSnapshot = GrantSnapshot
    { grantId :: CapabilityId
    , grantParentId :: Maybe CapabilityId
    , grantScope :: Scope
    , grantPermissions :: Permissions
    , grantExpiresAt :: Maybe UTCTime
    , grantDepth :: Int
    , grantOneTime :: Maybe OneTime
    -- ^ There is no value for a usual grant, such as the root.
    , grantAdditionsLeft :: Maybe Natural
    -- ^ How many articles a grant with AddArticles can still add, if there is a limit, which the root never has.
    }
    deriving stock (Eq, Show)

-- | The state of a one-time grant, which can’t be used and has no children until it is opened.
data OneTime = Unopened | Opened
    deriving stock (Eq, Show)

isUnopened :: GrantSnapshot -> Bool
isUnopened grant = grantOneTime grant == Just Unopened

maxDelegationDepth :: Int
maxDelegationDepth = 4

maxAdditions :: Natural
maxAdditions = 1000

-- | The grant of the owner, the only one without a parent.
rootGrant :: CapabilityId -> CollectionId -> GrantSnapshot
rootGrant identifier collection =
    GrantSnapshot
        { grantId = identifier
        , grantParentId = Nothing
        , grantScope = WholeCollection collection
        , grantPermissions = allPermissions
        , grantExpiresAt = Nothing
        , grantDepth = 0
        , grantOneTime = Nothing
        , grantAdditionsLeft = Nothing
        }

-- | Whether the fields of a grant fit together, so far as this can be told without its parent.
hasValidShape :: GrantSnapshot -> Bool
hasValidShape grant = case grantParentId grant of
    Nothing -> grant == rootGrant (grantId grant) (scopeCollection (grantScope grant))
    Just parent ->
        parent /= grantId grant
            && isJust (grantExpiresAt grant)
            && grantDepth grant >= 1
            && grantDepth grant <= maxDelegationDepth
            && maybe True validAdditions (grantAdditionsLeft grant)
  where
    validAdditions left = left <= maxAdditions && AddArticles `Set.member` grantPermissions grant

-- | The permissions that a child can have, whether or not they are effective.
delegablePermissions :: GrantSnapshot -> Permissions
delegablePermissions grant
    | isJust (grantAdditionsLeft grant) = Set.delete AddArticles (grantPermissions grant)
    | otherwise = grantPermissions grant

effectivePermissions :: GrantSnapshot -> Permissions
effectivePermissions grant
    | Delegate `Set.member` permissions && grantDepth grant < maxDelegationDepth = permissions
    | otherwise = permissions `Set.difference` Set.fromList [Delegate, InspectLinks, RevokeLinks]
  where
    permissions = grantPermissions grant

-- | The effective permissions of a child that gets as many as possible, or none if the grant can’t have a child.
issuablePermissions :: GrantSnapshot -> Permissions
issuablePermissions grant
    | Delegate `Set.member` effectivePermissions grant = effectivePermissions grant{grantDepth = grantDepth grant + 1, grantPermissions = delegablePermissions grant}
    | otherwise = Set.empty

------------------------------------------------------------------------
-- Grant chains
------------------------------------------------------------------------

-- | A grant and its ancestors, which were valid at the time of 'chainCheckedAt'.
data ValidChain = ValidChain UTCTime (NonEmpty GrantSnapshot)
    deriving stock (Eq, Show)

-- | The checked grants from the requested grant back to the root.
chainGrants :: ValidChain -> NonEmpty GrantSnapshot
chainGrants (ValidChain _ grants) = grants

chainCheckedAt :: ValidChain -> UTCTime
chainCheckedAt (ValidChain instant _) = instant

-- | Reasons to reject the path from a grant to its root, in the order in which they are checked. The edges are checked from the root to the grant.
data ChainError
    = ChainTooLong
    | CollectionMismatch
    | RepeatedGrantId
    | InvalidRoot
    | InvalidEdge AttenuationError
    deriving stock (Eq, Show)

-- | Reasons to reject a child under its parent, in the order in which they are checked. The parent is the root or has passed them before.
data AttenuationError
    = ParentUnopened
    | DelegateRequired
    | InvalidChild
    | ChildExpired
    | ParentMismatch
    | DepthMismatch
    | ScopeWidened
    | PermissionsIncreased
    | ChildOutlivesParent
    deriving stock (Eq, Show)

validateChain :: UTCTime -> CollectionId -> NonEmpty GrantSnapshot -> Either ChainError ValidChain
validateChain instant collection path = ValidChain instant path <$ checkPath (Just instant) collection path

-- | The same checks for the path of a grant that is only managed and may have expired, so they give no t'ValidChain'.
validateGrantStructure :: CollectionId -> NonEmpty GrantSnapshot -> Either ChainError ()
validateGrantStructure = checkPath Nothing

-- | Without a time, no grant counts as expired.
checkPath :: Maybe UTCTime -> CollectionId -> NonEmpty GrantSnapshot -> Either ChainError ()
checkPath now collection path
    | not (null (NonEmpty.drop (maxDelegationDepth + 1) path)) = Left ChainTooLong
    | any ((/= collection) . scopeCollection . grantScope) path = Left CollectionMismatch
    | Set.size (Set.fromList (toList identifiers)) /= NonEmpty.length path = Left RepeatedGrantId
    | root /= rootGrant (grantId root) collection = Left InvalidRoot
    | otherwise = first InvalidEdge (zipWithM_ (checkEdge now) (toList fromRoot) (NonEmpty.tail fromRoot))
  where
    identifiers = grantId <$> path
    fromRoot@(root :| _) = NonEmpty.reverse path

checkEdge :: Maybe UTCTime -> GrantSnapshot -> GrantSnapshot -> Either AttenuationError ()
checkEdge now parent child
    | isUnopened parent = Left ParentUnopened
    | Delegate `Set.notMember` grantPermissions parent = Left DelegateRequired
    | not (hasValidShape child) = Left InvalidChild
    | Just deadline <- grantExpiresAt child, Just instant <- now, deadline <= instant = Left ChildExpired
    | grantParentId child /= Just (grantId parent) = Left ParentMismatch
    | grantDepth child /= grantDepth parent + 1 = Left DepthMismatch
    | not (scopeSubsetOf (grantScope child) (grantScope parent)) = Left ScopeWidened
    | not (grantPermissions child `Set.isSubsetOf` delegablePermissions parent) = Left PermissionsIncreased
    | Just deadline <- grantExpiresAt child, Just latest <- grantExpiresAt parent, deadline > latest = Left ChildOutlivesParent
    | otherwise = Right ()
