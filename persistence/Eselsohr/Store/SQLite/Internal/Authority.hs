{- |
Module      : Eselsohr.Store.SQLite.Internal.Authority
Description : Transactions that begin with a decision of the operation policy

'readAs' and 'writeAs' are the only way into a transaction for a holder.
They load the chain of its grant, take the time once, and run the given action only if the policy allows the t'Operation', so nobody can forget this decision.
The action gets the chain, which contains this time.
If it proposes or loads a link, it has to ask the policy about this link with 'permit', and only the tests notice if it doesn’t.
-}
module Eselsohr.Store.SQLite.Internal.Authority
    ( readAs
    , writeAs
    , permit
    , loadPath
    ) where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Database.SQLite.Simple (Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Authorization (Operation, PolicyError (..), decide)
import Eselsohr.Capability
import Eselsohr.Id (CapabilityId)
import Eselsohr.Store.SQLite.Bearer (bearerCollection, bearerHash)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Holder (Holder (..))
import Eselsohr.Store.SQLite.Internal.GrantRows (grantColumns)
import Eselsohr.Store.SQLite.Internal.Transaction
import Eselsohr.Store.SQLite.Open (OpenError (..), checkCollection)

readAs :: Holder -> Operation -> (ValidChain -> ReadTx a) -> IO (Either StoreError a)
readAs holder operation action = runReadTransaction (holderConnection holder) (authorize holder operation >>= action)

writeAs :: Holder -> Operation -> (ValidChain -> WriteTx a) -> IO (Either StoreError a)
writeAs holder operation action = runWriteTransaction (holderConnection holder) (authorize holder operation >>= action)

authorize :: Holder -> Operation -> Tx mode ValidChain
authorize holder operation = do
    -- Another program could have changed the file since it was opened.
    reading (`checkCollection` bearerCollection bearer) >>= checked . first openingError
    leaf <- findGrant "token_hash" (bearerHash bearer) >>= checked . maybe (Left StoreDenied) Right

    grants <- loadChain StoreDenied maxDelegationDepth leaf
    roots <- reading (`SQL.query_` "SELECT id FROM capability WHERE parent_id IS NULL LIMIT 2")
    checked $ unless (roots == [Only (toCapabilityBytes (grantId (NonEmpty.last grants)))]) (Left StoreCorrupt)

    instant <- liftTxIO (holderClock holder)
    chain <- checked . first (const StoreDenied) $ validateChain instant grants
    chain <$ permit chain operation
  where
    bearer = holderBearer holder

-- | The path of a target comes from storage, so an invalid one is corruption instead of a denial.
permit :: ValidChain -> Operation -> Tx mode ()
permit chain = checked . first failure . decide chain
  where
    failure = \case
        TargetChainRejected _ -> StoreCorrupt
        _ -> StoreDenied

-- | The path from a stored grant to the root, or 'Nothing' if there is no such grant.
loadPath :: CapabilityId -> Tx mode (Maybe (NonEmpty GrantSnapshot))
loadPath identifier = loadGrant identifier >>= traverse (loadChain StoreCorrupt maxDelegationDepth)

-- | Fail with the given error if an ancestor is missing or the chain is too long, which also ends a cycle.
loadChain :: StoreError -> Int -> GrantSnapshot -> Tx mode (NonEmpty GrantSnapshot)
loadChain incomplete remaining grant = case grantParentId grant of
    Nothing -> pure (NonEmpty.singleton grant)
    Just parent -> do
        checked $ unless (remaining > 0) (Left incomplete)
        ancestor <- loadGrant parent >>= checked . maybe (Left incomplete) Right
        NonEmpty.cons grant <$> loadChain incomplete (remaining - 1) ancestor

-- | Load the grant whose column contains these bytes, with its permissions but without a check of its parents or its deadline.
findGrant :: SQL.Query -> ByteString -> Tx mode (Maybe GrantSnapshot)
findGrant column bytes = do
    rows <- reading $ \connection -> SQL.query connection ("SELECT " <> grantColumns <> " FROM capability WHERE " <> column <> " = ? LIMIT 2") (Only bytes)
    case rows of
        [] -> pure Nothing
        [row] -> Just . storedGrant <$> decoded (fromGrantRow row)
        _ -> checked (Left StoreCorrupt)

loadGrant :: CapabilityId -> Tx mode (Maybe GrantSnapshot)
loadGrant = findGrant "id" . toCapabilityBytes

openingError :: OpenError -> StoreError
openingError = \case
    InvalidMetadata -> StoreCorrupt
    Busy -> StoreBusy
    _ -> StoreFault
