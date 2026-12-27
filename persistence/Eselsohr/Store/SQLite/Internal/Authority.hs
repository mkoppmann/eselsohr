{- |
Module      : Eselsohr.Store.SQLite.Internal.Authority
Description : Stored grant validation inside protected transactions

A transaction for a holder only runs an t'Authorized' action, which begins with one of the checks in this module, so an operation that gets a holder can’t leave out the check.
The checks load the chain of the holder’s bearer and let the operation policy decide, before the protected operations construct their sealed requests.
Each samples the clock once, after it has loaded the chain, and some return this time or the checked chain, so that an operation that needs them doesn’t sample the clock again.
-}
module Eselsohr.Store.SQLite.Internal.Authority
    ( -- * Holders of links
      Holder (holderBearer, holderClock)
    , newHolder

      -- * Transactions that begin with a check
    , Authorized
    , followedBy
    , runReadTransaction
    , runWriteTransaction

      -- * Checks
    , authorize
    , authorizeAll
    , authorizeAt
    , authorizeChild
    , authorizeChain
    , authorizeRevocation
    ) where

import Control.Monad (unless, void, (>=>))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection, Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Authorization (Operation (..), PolicyError (..), decide)
import Eselsohr.Capability
import Eselsohr.Id (CapabilityId)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, bearerHash)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Internal.GrantRows (grantColumns)
import Eselsohr.Store.SQLite.Internal.Transaction
import Eselsohr.Store.SQLite.Open (OpenError (..), checkCollection)

------------------------------------------------------------------------
-- Holders of links
------------------------------------------------------------------------

{- | A presented bearer, the opened file of its collection, and the clock that tells whether its grant has expired.
Only this module sees the connection in it, so everything for a holder happens in a transaction that begins with a check.
-}
data Holder = Holder
    { holderConnection :: Connection
    , holderBearer :: Bearer
    , holderClock :: IO UTCTime
    }

newHolder :: Connection -> Bearer -> IO UTCTime -> Holder
newHolder = Holder

------------------------------------------------------------------------
-- Transactions that begin with a check
------------------------------------------------------------------------

type role Authorized nominal nominal representational

{- | An action that begins with a check of the presented grant.
It is no 'Applicative', because 'pure' would create one without a check.
-}
newtype Authorized (mode :: TxMode) tx a = Authorized {begin :: Holder -> Tx mode tx a}
    deriving stock (Functor)

followedBy :: Authorized mode tx a -> (a -> Tx mode tx b) -> Authorized mode tx b
followedBy action next = Authorized (begin action >=> next)

runReadTransaction :: Holder -> (forall tx. Authorized ReadMode tx a) -> IO (Either StoreError a)
runReadTransaction holder action = runReadTx (holderConnection holder) (begin action holder)

runWriteTransaction :: Holder -> (forall tx. Authorized WriteMode tx a) -> IO (Either StoreError a)
runWriteTransaction holder action = runWriteTx (holderConnection holder) (begin action holder)

------------------------------------------------------------------------
-- Checks
------------------------------------------------------------------------

authorize :: Operation -> Authorized mode tx ()
authorize = void . authorizeAt

authorizeAll :: NonEmpty Operation -> Authorized mode tx ()
authorizeAll operations = Authorized $ \holder -> do
    chain <- loadAuthority holder
    for_ operations (permit chain)

-- | Return the acting grant and the time of the check.
authorizeAt :: Operation -> Authorized mode tx (GrantSnapshot, UTCTime)
authorizeAt operation = describe <$> authorizeChain operation
  where
    describe chain = (NonEmpty.head (chainGrants chain), chainCheckedAt chain)

authorizeChain :: Operation -> Authorized mode tx ValidChain
authorizeChain operation = Authorized $ \holder -> do
    chain <- loadAuthority holder
    permit chain operation
    pure chain

-- | Authorize the child that the caller proposes for the sampled time, the acting grant, and a new identifier, and return exactly this child and time.
authorizeChild :: IO CapabilityId -> (UTCTime -> GrantSnapshot -> CapabilityId -> GrantSnapshot) -> Authorized WriteMode tx (GrantSnapshot, UTCTime)
authorizeChild generate propose = Authorized $ \holder -> do
    chain <- loadAuthority holder
    identifier <- liftTxIO generate
    let instant = chainCheckedAt chain
        child = propose instant (NonEmpty.head (chainGrants chain)) identifier
    permit chain (IssueChild child)
    pure (child, instant)

-- | Load the link and its path only after checking that the acting grant can revoke links at all, and return 'Nothing' if there is no such link.
authorizeRevocation :: CapabilityId -> Authorized WriteMode tx (Maybe GrantSnapshot)
authorizeRevocation target =
    authorizeChain RevokeDescendants `followedBy` \chain -> do
        stored <- loadGrant target
        for_ stored $ \link -> do
            path <- loadChain StoreCorrupt maxDelegationDepth link
            permit chain (RevokeLink path)
        pure stored

-- | The path of a target comes from storage, so an invalid one is corruption instead of a denial.
permit :: ValidChain -> Operation -> Tx mode tx ()
permit chain = checked . first failure . decide chain
  where
    failure = \case
        TargetChainRejected _ -> StoreCorrupt
        _ -> StoreDenied

loadAuthority :: Holder -> Tx mode tx ValidChain
loadAuthority holder = do
    -- Another program could have changed the file since it was opened.
    reading (`checkCollection` bearerCollection bearer) >>= checked . first openingError
    leaf <- findGrant "token_hash" (bearerHash bearer) >>= checked . maybe (Left StoreDenied) Right

    grants <- loadChain StoreDenied maxDelegationDepth leaf
    roots <- reading (`SQL.query_` "SELECT id FROM capability WHERE parent_id IS NULL LIMIT 2")
    checked $ unless (roots == [Only (toCapabilityBytes (grantId (NonEmpty.last grants)))]) (Left StoreCorrupt)

    instant <- liftTxIO (holderClock holder)
    checked . first (const StoreDenied) $ validateChain instant grants
  where
    bearer = holderBearer holder

-- | Fail with the given error if an ancestor is missing or the chain is too long, which also ends a cycle.
loadChain :: StoreError -> Int -> GrantSnapshot -> Tx mode tx (NonEmpty GrantSnapshot)
loadChain incomplete remaining grant = case grantParentId grant of
    Nothing -> pure (NonEmpty.singleton grant)
    Just parent -> do
        checked $ unless (remaining > 0) (Left incomplete)
        ancestor <- loadGrant parent >>= checked . maybe (Left incomplete) Right
        NonEmpty.cons grant <$> loadChain incomplete (remaining - 1) ancestor

-- | Load the grant whose column contains these bytes, with its permissions but without a check of its parents or its deadline.
findGrant :: SQL.Query -> ByteString -> Tx mode tx (Maybe GrantSnapshot)
findGrant column bytes = do
    rows <- reading $ \connection -> SQL.query connection ("SELECT " <> grantColumns <> " FROM capability WHERE " <> column <> " = ? LIMIT 2") (Only bytes)
    case rows of
        [] -> pure Nothing
        [row] -> Just . storedGrant <$> decoded (fromGrantRow row)
        _ -> checked (Left StoreCorrupt)

loadGrant :: CapabilityId -> Tx mode tx (Maybe GrantSnapshot)
loadGrant = findGrant "id" . toCapabilityBytes

openingError :: OpenError -> StoreError
openingError = \case
    InvalidMetadata -> StoreCorrupt
    Busy -> StoreBusy
    _ -> StoreFault
