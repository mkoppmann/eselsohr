{- |
Module      : Eselsohr.Store.SQLite.Internal.Authority
Description : Stored grant validation inside protected transactions

'authorize' resolves the transaction's bearer to a stored grant and loads that grant's ancestry within the delegation depth limit.
It checks that the chain ends at the sole stored root, then samples the transaction's clock and checks expiration and operation policy.
'authorizeAll' does the same for an edit that consists of several operations, all of them at one time.
'authorizeAt' performs the same checks and also returns the acting grant together with the sampled time, so an operation can describe this grant or record the instant at which it was authorized without sampling the clock again.
'authorizeChild' authorizes the issuance of a child that depends on both, and returns this child and the time.
'authorizeChain' returns the whole checked chain, with which the policy can then decide about each link that an operation has loaded.
'authorizeRevocation' authorizes the revocation of one stored link, whose path it loads only after it has checked that the acting grant can revoke links at all.

The protected operations use these helpers before constructing their sealed requests.
The connection, bearer, and clock come from the current transaction.
-}
module Eselsohr.Store.SQLite.Internal.Authority
    ( authorize
    , authorizeAll
    , authorizeAt
    , authorizeChild
    , authorizeChain
    , authorizeRevocation
    ) where

import Control.Monad (unless, void)
import Data.Bifunctor (first)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Time (UTCTime)
import Database.SQLite.Simple (Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Authorization (Operation (..), PolicyError (..), decide)
import Eselsohr.Capability
import Eselsohr.Id (CapabilityId)
import Eselsohr.Store.SQLite.Bearer (bearerCollection, lookupBearer)
import Eselsohr.Store.SQLite.Bearer qualified as Bearer
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Internal.Transaction

authorize :: Operation -> Tx mode tx ()
authorize = void . authorizeAt

-- | Authorize every operation for the one time sample of the check, or fail if the policy denies one of them.
authorizeAll :: NonEmpty Operation -> Tx mode tx ()
authorizeAll operations = do
    chain <- loadAuthority
    for_ operations (permit chain)

-- | Authorize the operation and return the acting grant at the start of the checked chain and the one time sample of the check.
authorizeAt :: Operation -> Tx mode tx (GrantSnapshot, UTCTime)
authorizeAt operation = do
    chain <- authorizeChain operation
    pure (NonEmpty.head (chainGrants chain), chainCheckedAt chain)

-- | Authorize the operation and return the checked chain.
authorizeChain :: Operation -> Tx mode tx ValidChain
authorizeChain operation = do
    chain <- loadAuthority
    permit chain operation
    pure chain

-- | Authorize the child that the caller proposes for the sampled time and the acting grant, and return exactly this child and time.
authorizeChild :: (UTCTime -> GrantSnapshot -> GrantSnapshot) -> WriteTx tx (GrantSnapshot, UTCTime)
authorizeChild propose = do
    chain <- loadAuthority
    let instant = chainCheckedAt chain
        child = propose instant (NonEmpty.head (chainGrants chain))
    permit chain (IssueChild child)
    pure (child, instant)

-- | Authorize the revocation of a link with its stored path, and return this link, or 'Nothing' if it doesn’t exist.
authorizeRevocation :: CapabilityId -> WriteTx tx (Maybe GrantSnapshot)
authorizeRevocation target = do
    chain <- authorizeChain RevokeDescendants
    stored <- loadGrant target
    for_ stored $ \link -> do
        path <- loadChain StoreCorrupt maxDelegationDepth link
        permit chain (RevokeLink target (NonEmpty.toList path))
    pure stored

{- | Decide at the time at which the chain was validated.
The path of a target comes from storage, so an invalid one is corruption instead of a denial.
-}
permit :: ValidChain -> Operation -> Tx mode tx ()
permit chain = checked . first failure . decide (chainCheckedAt chain) chain
  where
    failure = \case
        TargetChainRejected _ -> StoreCorrupt
        _ -> StoreDenied

-- | The chain of the presented grant, validated at the one time sample of the transaction.
loadAuthority :: Tx mode tx ValidChain
loadAuthority = do
    TxContext connection bearer clock <- askContext
    matched <- liftTxIO (lookupBearer connection bearer) >>= checked . first lookupError
    leaf <- checked (maybe (Left StoreDenied) (Right . storedGrant) matched)

    grants <- loadChain StoreDenied maxDelegationDepth leaf
    roots <- liftTxIO (SQL.query_ connection "SELECT id FROM capability WHERE parent_id IS NULL LIMIT 2")
    rootId <- decoded . toCapabilityBytes . grantId $ NonEmpty.last grants
    checked $ unless (roots == [Only rootId]) (Left StoreCorrupt)

    instant <- liftTxIO clock
    checked . first (const StoreDenied) $ validateChain instant (bearerCollection bearer) (grantId leaf) (NonEmpty.toList grants)

{- | Load the chain from a grant up to its root, or fail with the given error if an ancestor is missing or the chain is too long.
The limit on the number of ancestors also ends a cycle.
-}
loadChain :: StoreError -> Int -> GrantSnapshot -> Tx mode tx (NonEmpty GrantSnapshot)
loadChain incomplete remaining grant = case grantParentId grant of
    Nothing -> pure (NonEmpty.singleton grant)
    Just parent -> do
        checked $ unless (remaining > 0) (Left incomplete)
        ancestor <- loadGrant parent >>= checked . maybe (Left incomplete) Right
        NonEmpty.cons grant <$> loadChain incomplete (remaining - 1) ancestor

loadGrant :: CapabilityId -> Tx mode tx (Maybe GrantSnapshot)
loadGrant grant = do
    TxContext connection bearer _ <- askContext
    identifier <- decoded (toCapabilityBytes grant)
    rows <- liftTxIO (SQL.query connection "SELECT id, token_hash, parent_id, scope_article_id, expires_at, depth, petname FROM capability WHERE id = ? LIMIT 2" (Only identifier))
    case rows of
        [] -> pure Nothing
        [row] -> do
            permissions <- liftTxIO (SQL.query connection "SELECT capability_id, permission FROM capability_permission WHERE capability_id = ? LIMIT 10" (Only identifier))
            Just . storedGrant <$> decoded (fromGrantRows (bearerCollection bearer) row permissions)
        _ -> checked (Left StoreCorrupt)

lookupError :: Bearer.LookupError -> StoreError
lookupError = \case
    Bearer.CorruptData -> StoreCorrupt
    Bearer.LookupBusy -> StoreBusy
    _ -> StoreFault
