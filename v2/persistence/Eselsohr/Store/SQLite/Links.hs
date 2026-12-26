{- |
Module      : Eselsohr.Store.SQLite.Links
Description : Protected issuance of links

'issueLink' returns the bearer of the new link, which exists nowhere else, because storage keeps only its hash.
Whoever predicts the bytes of the generator knows the secret, so outside of tests the generator must be the one of the operating system.

The caller chooses only what a t'LinkRequest' contains.
The operation policy decides about the whole chain with the proposed child, and the t'IssuanceRequest' seals this child and its bearer, so 'writeLink' stores exactly the grant that was checked.
The deadline is based on the sampled time without its fraction of a microsecond, which storage can’t represent.
The result contains the same time, since with the exact one, the time left would be a fraction of a microsecond below the requested days.

Expired links and the owner link count against the t'LinkLimits', and the owner has a higher limit, so no other holder can keep the owner from issuing links.
Only a caller whose request was authorized receives 'LinkLimitReached' or 'ArticleMissing', and the article is looked up last, so a full collection doesn’t tell whether it exists.
-}
module Eselsohr.Store.SQLite.Links
    ( issueLink
    , LinkLimits (..)
    , linkLimits
    , checkIssuance
    , writeLink
    ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection, Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Capability (GrantSnapshot (..), Scope (..))
import Eselsohr.Link (LinkRequest (..), proposeChild, renderLinkName)
import Eselsohr.Store (IssueResult (..), IssuedLink (..), grantView)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, bearerHash, newBearer, renderBearer)
import Eselsohr.Store.SQLite.Codec (StoredGrant (..), fromCapabilityBytes, toArticleBytes, toGrantRows, wholeMicroseconds)
import Eselsohr.Store.SQLite.Internal.Authority (authorizeChild)
import Eselsohr.Store.SQLite.Internal.GrantRows (insertGrantRows)
import Eselsohr.Store.SQLite.Internal.Random (randomUuidBytes)
import Eselsohr.Store.SQLite.Internal.Transaction
import Numeric.Natural (Natural)

-- | How many links a collection may store before the owner, or any other holder, can issue no more.
data LinkLimits = LinkLimits
    { ownerLimit :: Natural
    , holderLimit :: Natural
    }

linkLimits :: LinkLimits
linkLimits = LinkLimits{ownerLimit = 1000, holderLimit = 900}

type role IssuanceRequest nominal

-- | The checked child with the hash of its bearer, this bearer, and the time on which the deadline is based.
data IssuanceRequest tx = IssuanceRequest StoredGrant Bearer UTCTime

issueLink :: Connection -> Bearer -> IO UTCTime -> LinkLimits -> (Int -> IO ByteString) -> LinkRequest -> IO (Either StoreError IssueResult)
issueLink connection bearer clock limits randomBytes request =
    runWriteTransaction connection bearer clock $ do
        issuance <- checkIssuance randomBytes request
        full <- isFull limits issuance
        if full then pure LinkLimitReached else writeLink issuance

checkIssuance :: (Int -> IO ByteString) -> LinkRequest -> WriteTx tx (IssuanceRequest tx)
checkIssuance randomBytes request = do
    TxContext _ bearer _ <- askContext
    identifier <- liftTxIO (randomUuidBytes randomBytes) >>= generated . fromCapabilityBytes
    (child, instant) <- authorizeChild $ \sampled acting -> proposeChild (wholeMicroseconds sampled) acting identifier request

    issued <- liftTxIO (randomBytes 32) >>= generated . newBearer (bearerCollection bearer)
    pure (IssuanceRequest (StoredGrant child (bearerHash issued) (renderLinkName <$> requestedName request)) issued (wholeMicroseconds instant))
  where
    -- Only a generator that returns a wrong number of bytes gives malformed values.
    generated :: Either e a -> WriteTx tx a
    generated = checked . first (const StoreFault)

isFull :: LinkLimits -> IssuanceRequest tx -> WriteTx tx Bool
isFull limits (IssuanceRequest child _ _) = do
    TxContext connection _ _ <- askContext
    counts <- liftTxIO (SQL.query_ connection "SELECT count(*) FROM capability")
    checked $ case counts of
        [Only count] -> Right (count >= toInteger limit)
        _ -> Left StoreCorrupt
  where
    -- Only the owner link is at depth zero, so only its children are at depth one.
    limit = if grantDepth (storedGrant child) == 1 then ownerLimit limits else holderLimit limits

writeLink :: IssuanceRequest tx -> WriteTx tx IssueResult
writeLink (IssuanceRequest child issued instant) = do
    TxContext connection bearer _ <- askContext
    exists <- scopeExists (grantScope grant)
    if exists
        then do
            rows <- decoded (toGrantRows (bearerCollection bearer) child)
            liftTxIO (insertGrantRows connection rows)
            pure . Issued $ IssuedLink (renderBearer issued) instant (grantView grant)
        else pure ArticleMissing
  where
    grant = storedGrant child

scopeExists :: Scope -> WriteTx tx Bool
scopeExists = \case
    WholeCollection _ -> pure True
    OneArticle _ article -> do
        TxContext connection _ _ <- askContext
        bytes <- decoded (toArticleBytes article)
        rows <- liftTxIO (SQL.query connection "SELECT 1 FROM article WHERE id = ? LIMIT 1" (Only bytes)) :: WriteTx tx [Only Int]
        pure (not (null rows))
