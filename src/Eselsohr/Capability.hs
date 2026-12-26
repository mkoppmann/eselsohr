{- |
Module      : Eselsohr.Capability
Description : Grant permissions, delegation limits, and ancestry validation

'attenuates' checks the delegation limits between one parent and its child, and 'validateChain' a whole path from a grant to its root, including every expiration.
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
    , Scope (..)
    , scopeCollection
    , permissionsSubsetOf
    , scopeSubsetOf

      -- * Delegation
    , GrantSnapshot (..)
    , OneTime (..)
    , isUnopened
    , AttenuationError (..)
    , maxDelegationDepth
    , maxAdditions
    , hasValidShape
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

-- The order of permissions has no meaning, so use 'permissionsSubsetOf' to compare them.
type Permissions = Set Permission

data Scope
    = WholeCollection CollectionId
    | OneArticle CollectionId ArticleId
    deriving stock (Eq, Show)

scopeCollection :: Scope -> CollectionId
scopeCollection = \case
    WholeCollection collection -> collection
    OneArticle collection _ -> collection

permissionsSubsetOf :: Permissions -> Permissions -> Bool
permissionsSubsetOf = Set.isSubsetOf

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

-- | Reasons to reject an edge, in the order in which they are checked.
data AttenuationError
    = InvalidParent
    | ParentExpired
    | ParentUnopened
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

maxAdditions :: Natural
maxAdditions = 1000

attenuates :: UTCTime -> GrantSnapshot -> GrantSnapshot -> Either AttenuationError ()
attenuates instant = attenuatesWith (CheckExpiry instant)

data ExpiryCheck = CheckExpiry UTCTime | AllowExpired

isExpired :: ExpiryCheck -> Maybe UTCTime -> Bool
isExpired (CheckExpiry instant) deadline = maybe False (<= instant) deadline
isExpired AllowExpired _ = False

attenuatesWith :: ExpiryCheck -> GrantSnapshot -> GrantSnapshot -> Either AttenuationError ()
attenuatesWith expiry parent child
    | not (hasValidShape parent) = Left InvalidParent
    | isExpired expiry (grantExpiresAt parent) = Left ParentExpired
    | isUnopened parent = Left ParentUnopened
    | Delegate `Set.notMember` grantPermissions parent = Left DelegateRequired
    | grantDepth parent == maxDelegationDepth = Left DepthExhausted
    | not (validChildShape child) = Left InvalidChild
    | isExpired expiry (grantExpiresAt child) = Left ChildExpired
    | grantParentId child /= Just (grantId parent) || grantId child == grantId parent = Left ParentMismatch
    | grantDepth child /= grantDepth parent + 1 = Left DepthMismatch
    | not (scopeSubsetOf (grantScope child) (grantScope parent)) = Left ScopeWidened
    | not (permissionsSubsetOf (grantPermissions child) (delegablePermissions parent)) = Left PermissionsIncreased
    | Just parentDeadline <- grantExpiresAt parent
    , Just childDeadline <- grantExpiresAt child
    , childDeadline > parentDeadline =
        Left ChildOutlivesParent
    | otherwise = Right ()

-- | Whether the fields of a grant fit together, so far as this can be told without its parent.
hasValidShape :: GrantSnapshot -> Bool
hasValidShape grant = case grantParentId grant of
    Nothing -> validRootShape grant
    Just _ -> validChildShape grant

validRootShape :: GrantSnapshot -> Bool
validRootShape grant = case (grantParentId grant, grantScope grant) of
    (Nothing, WholeCollection _) ->
        grantDepth grant == 0
            && isNothing (grantExpiresAt grant)
            && isNothing (grantOneTime grant)
            && isNothing (grantAdditionsLeft grant)
            && grantPermissions grant == Set.fromList [minBound .. maxBound]
    _ -> False

validChildShape :: GrantSnapshot -> Bool
validChildShape grant = case (grantParentId grant, grantExpiresAt grant) of
    (Just parent, Just _) ->
        parent /= grantId grant
            && grantDepth grant >= 1
            && grantDepth grant <= maxDelegationDepth
            && maybe True validAdditions (grantAdditionsLeft grant)
    _ -> False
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

-- | Reasons to reject a chain, in the order in which they are checked. The edges are checked from the root to the requested grant.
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

-- | The checked grants from the requested grant back to the root.
chainGrants :: ValidChain -> NonEmpty GrantSnapshot
chainGrants (ValidChain _ grants) = grants

chainCheckedAt :: ValidChain -> UTCTime
chainCheckedAt (ValidChain instant _) = instant

validateChain :: UTCTime -> CollectionId -> CapabilityId -> [GrantSnapshot] -> Either ChainError ValidChain
validateChain instant collection requested snapshots =
    ValidChain instant <$> checkGrantChain (CheckExpiry instant) collection requested snapshots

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
