{- |
Module      : Eselsohr.Store.SQLite.Links
Description : Protected issuance of links

'issueLink' stores a child of the presented grant and returns its bearer, which exists nowhere else, because storage keeps only its hash.
It takes the limits on the number of links, which are 'linkLimits' outside of tests, and a random generator that returns as many bytes as it is asked for.
Whoever predicts these bytes knows the secret, so outside of tests this must be the generator of the operating system.

The caller chooses only what a t'LinkRequest' contains.
In one write transaction, 'checkIssuance' completes this to a child of the acting grant with 'proposeChild' and a fresh identifier, lets the operation policy decide about the whole chain with this child, and then draws the secret.
The t'IssuanceRequest' seals the child and its bearer, so 'writeLink' stores exactly the grant that was checked.
The clock is sampled once, and the deadline is based on this time without its fraction of a microsecond, which storage can’t represent.
The result contains the same time, since with the exact one, the time left would be a fraction of a microsecond below the requested days.
If the deadline is that of the parent, the time left is too long by this fraction instead.

If the collection stores as many links as the limit of the holder, including the owner link and expired ones, the result is 'LinkLimitReached'.
The limit of the owner is higher, so no other holder can keep the owner from issuing links.
If the article of the new link doesn’t exist, it is 'ArticleMissing'.
Both store nothing, and only a caller whose request was authorized receives them; the article is looked up last, so a full collection doesn’t tell whether it exists.
An identifier or secret that is already stored fails the transaction.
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

-- | Whether the collection has reached the limit of the holder who issues this link.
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

-- | Store the child of the checked request, unless its article doesn’t exist, and return its bearer.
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
