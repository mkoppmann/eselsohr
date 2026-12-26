{- |
Module      : Eselsohr.Store.SQLite.Internal.Authority
Description : Stored grant validation inside protected transactions

The functions load the chain of the transaction’s bearer and let the operation policy decide, before the protected operations construct their sealed requests.
Each samples the clock once, after it has loaded the chain, and some return this time or the checked chain, so that an operation that needs them doesn’t sample the clock again.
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

authorizeAll :: NonEmpty Operation -> Tx mode tx ()
authorizeAll operations = do
    chain <- loadAuthority
    for_ operations (permit chain)

-- | Return the acting grant and the time of the check.
authorizeAt :: Operation -> Tx mode tx (GrantSnapshot, UTCTime)
authorizeAt operation = do
    chain <- authorizeChain operation
    pure (NonEmpty.head (chainGrants chain), chainCheckedAt chain)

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

-- | Load the link and its path only after checking that the acting grant can revoke links at all, and return 'Nothing' if there is no such link.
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

-- | Fail with the given error if an ancestor is missing or the chain is too long, which also ends a cycle.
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
