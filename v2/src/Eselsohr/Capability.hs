{- |
Module      : Eselsohr.Capability
Description : Grant permissions, delegation limits, and ancestry validation

Grants associate permission sets with a collection or article and, for delegated grants, an expiration time.
'permissionsSubsetOf' and 'scopeSubsetOf' compare a candidate permission set or scope with its containing parent, and 'scopeCollection' names the collection of either kind of scope.

'attenuates' checks the delegation limits for one parent and child.
'validateChain' checks a supplied path from a grant back to its root, including every ancestor's expiration, and returns a t'ValidChain'.
'validateGrantStructure' performs ancestry validation while allowing expired grants for link management.

A grant can hold permissions that it can’t use: Delegate, InspectLinks, and RevokeLinks are about the links below a grant, and a grant without Delegate or at the last depth has none.
'effectivePermissions' leaves them out, and 'issuablePermissions' are those that a child of a grant could hold, without the ones that it couldn’t use for this reason.
Whether a child can use the others depends on its scope and on each other.
Both functions serve to describe a grant to its holder, and the operation policy uses the first one to decide whether the grant can inspect or revoke links at all; validation and the other decisions look at the held permissions.
-}
module Eselsohr.Capability
    ( -- * Permissions and scopes
      Permission (..)
    , Permissions
    , Scope (..)
    , scopeCollection
    , permissionsSubsetOf
    , scopeSubsetOf

      -- * Delegation
    , GrantSnapshot (..)
    , AttenuationError (..)
    , maxDelegationDepth
    , attenuates
    , effectivePermissions
    , issuablePermissions

      -- * Grant chains
    , ValidChain
    , ChainError (..)
    , validateChain
    , validateGrantStructure
    , chainGrants
    , chainCheckedAt
    ) where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Time (UTCTime)
import Eselsohr.Id (ArticleId, CapabilityId, CollectionId)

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

-- Permission ordering serves set storage; inclusion uses permissionsSubsetOf.
type Permissions = Set Permission

-- | The collection or article targeted by a grant or operation.
data Scope
    = WholeCollection CollectionId
    | OneArticle CollectionId ArticleId
    deriving stock (Eq, Show)

scopeCollection :: Scope -> CollectionId
scopeCollection = \case
    WholeCollection collection -> collection
    OneArticle collection _ -> collection

-- | Check whether every candidate permission belongs to the parent set.
permissionsSubsetOf :: Permissions -> Permissions -> Bool
permissionsSubsetOf = Set.isSubsetOf

-- | Check a candidate scope against a containing parent in the same collection.
scopeSubsetOf :: Scope -> Scope -> Bool
scopeSubsetOf (WholeCollection candidate) (WholeCollection parent) = candidate == parent
scopeSubsetOf (OneArticle candidate _) (WholeCollection parent) = candidate == parent
scopeSubsetOf (WholeCollection _) (OneArticle _ _) = False
scopeSubsetOf (OneArticle candidate article) (OneArticle parent parentArticle) =
    candidate == parent && article == parentArticle

------------------------------------------------------------------------
-- Delegation
------------------------------------------------------------------------

-- | Unvalidated grant fields supplied to the policy checks.
data GrantSnapshot = GrantSnapshot
    { grantId :: CapabilityId
    , grantParentId :: Maybe CapabilityId
    , grantScope :: Scope
    , grantPermissions :: Permissions
    , grantExpiresAt :: Maybe UTCTime
    , grantDepth :: Int
    }
    deriving stock (Eq, Show)

-- | Reasons to reject an edge, in the order in which they are checked.
data AttenuationError
    = InvalidParent
    | ParentExpired
    | DelegateRequired
    | DepthExhausted
    | InvalidChild
    | ChildExpired
    | ParentMismatch
    | DepthMismatch
    | ScopeWidened
    | PermissionsIncreased
    | ChildOutlivesParent
    deriving stock (Eq, Show)

maxDelegationDepth :: Int
maxDelegationDepth = 4

-- | Check one parent-child edge at the supplied time, not the complete ancestry.
attenuates :: UTCTime -> GrantSnapshot -> GrantSnapshot -> Either AttenuationError ()
attenuates instant = attenuatesWith (CheckExpiry instant)

data ExpiryCheck = CheckExpiry UTCTime | AllowExpired

isExpired :: ExpiryCheck -> Maybe UTCTime -> Bool
isExpired (CheckExpiry instant) deadline = maybe False (<= instant) deadline
isExpired AllowExpired _ = False

attenuatesWith :: ExpiryCheck -> GrantSnapshot -> GrantSnapshot -> Either AttenuationError ()
attenuatesWith expiry parent child
    | not (validParentShape parent) = Left InvalidParent
    | isExpired expiry (grantExpiresAt parent) = Left ParentExpired
    | Delegate `Set.notMember` grantPermissions parent = Left DelegateRequired
    | grantDepth parent == maxDelegationDepth = Left DepthExhausted
    | not (validChildShape child) = Left InvalidChild
    | isExpired expiry (grantExpiresAt child) = Left ChildExpired
    | grantParentId child /= Just (grantId parent) || grantId child == grantId parent = Left ParentMismatch
    | grantDepth child /= grantDepth parent + 1 = Left DepthMismatch
    | not (scopeSubsetOf (grantScope child) (grantScope parent)) = Left ScopeWidened
    | not (permissionsSubsetOf (grantPermissions child) (grantPermissions parent)) = Left PermissionsIncreased
    | Just parentDeadline <- grantExpiresAt parent
    , Just childDeadline <- grantExpiresAt child
    , childDeadline > parentDeadline =
        Left ChildOutlivesParent
    | otherwise = Right ()

validParentShape :: GrantSnapshot -> Bool
validParentShape grant = case grantParentId grant of
    Nothing -> validRootShape grant
    Just _ -> validChildShape grant

validRootShape :: GrantSnapshot -> Bool
validRootShape grant = case (grantParentId grant, grantScope grant) of
    (Nothing, WholeCollection _) ->
        grantDepth grant == 0
            && isNothing (grantExpiresAt grant)
            && grantPermissions grant == Set.fromList [minBound .. maxBound]
    _ -> False

validChildShape :: GrantSnapshot -> Bool
validChildShape grant = case (grantParentId grant, grantExpiresAt grant) of
    (Just parent, Just _) ->
        parent /= grantId grant
            && grantDepth grant >= 1
            && grantDepth grant <= maxDelegationDepth
    _ -> False

-- | The permissions of a grant without those about links below it if it can’t have any.
effectivePermissions :: GrantSnapshot -> Permissions
effectivePermissions grant
    | Delegate `Set.member` permissions && grantDepth grant < maxDelegationDepth = permissions
    | otherwise = permissions `Set.difference` Set.fromList [Delegate, InspectLinks, RevokeLinks]
  where
    permissions = grantPermissions grant

-- | The effective permissions of a child that gets as many as possible, which are none if the grant can’t have one.
issuablePermissions :: GrantSnapshot -> Permissions
issuablePermissions grant
    | Delegate `Set.member` effectivePermissions grant = effectivePermissions grant{grantDepth = grantDepth grant + 1}
    | otherwise = Set.empty

------------------------------------------------------------------------
-- Grant chains
------------------------------------------------------------------------

-- | A grant and its ancestors, validated at the supplied time.
data ValidChain = ValidChain UTCTime (NonEmpty GrantSnapshot)
    deriving stock (Eq, Show)

-- | Reasons to reject a chain, in the order in which they are checked, with the edges from the root to the requested grant.
data ChainError
    = EmptyChain
    | ChainTooLong
    | RequestedGrantMismatch
    | CollectionMismatch
    | RepeatedGrantId
    | MissingRoot
    | InvalidRoot
    | InvalidEdge AttenuationError
    deriving stock (Eq, Show)

-- | Return the checked grants from the requested grant back to the root.
chainGrants :: ValidChain -> NonEmpty GrantSnapshot
chainGrants (ValidChain _ grants) = grants

chainCheckedAt :: ValidChain -> UTCTime
chainCheckedAt (ValidChain instant _) = instant

-- | Validate the requested grant and every supplied ancestor without repairing the path.
validateChain :: UTCTime -> CollectionId -> CapabilityId -> [GrantSnapshot] -> Either ChainError ValidChain
validateChain instant collection requested snapshots =
    ValidChain instant <$> checkGrantChain (CheckExpiry instant) collection requested snapshots

-- | Check parent links and delegation limits while allowing expired grants.
validateGrantStructure :: CollectionId -> CapabilityId -> [GrantSnapshot] -> Either ChainError (NonEmpty GrantSnapshot)
validateGrantStructure = checkGrantChain AllowExpired

checkGrantChain :: ExpiryCheck -> CollectionId -> CapabilityId -> [GrantSnapshot] -> Either ChainError (NonEmpty GrantSnapshot)
checkGrantChain expiry collection requested snapshots =
    case splitAt (maxDelegationDepth + 1) snapshots of
        (_, _ : _) -> Left ChainTooLong
        ([], []) -> Left EmptyChain
        (leaf : ancestors, []) -> checkBounded (leaf :| ancestors)
  where
    checkBounded grants@(leaf :| _)
        | grantId leaf /= requested = Left RequestedGrantMismatch
        | not (all (\grant -> scopeSubsetOf (grantScope grant) (WholeCollection collection)) grants) = Left CollectionMismatch
        | Set.size (Set.fromList (NonEmpty.toList identifiers)) /= NonEmpty.length grants = Left RepeatedGrantId
        | isJust (grantParentId root) = Left MissingRoot
        | not (validRootShape root) = Left InvalidRoot
        | otherwise = do
            checkEdges . reverse $ NonEmpty.toList grants
            Right grants
      where
        root = NonEmpty.last grants
        identifiers = grantId <$> grants
    checkEdges (parent : child : rest) = do
        first InvalidEdge $ attenuatesWith expiry parent child
        checkEdges (child : rest)
    checkEdges _ = Right ()
