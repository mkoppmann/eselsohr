{- |
Module      : Eselsohr.Store.SQLite.Links
Description : Protected issuance of links and opening of one-time links

'issueLink' returns the bearer of the new link, which exists nowhere else, because storage keeps only its hash.
Whoever predicts the bytes of the generator knows the secret, so outside of tests the generator must be the one of the operating system.

The caller chooses only what a t'LinkRequest' contains.
The operation policy decides about the whole chain with the proposed child, and the t'IssuanceRequest' seals this child and its bearer, so 'writeLink' stores exactly the grant that was checked.
The deadline is based on the sampled time without its fraction of a microsecond, which storage can’t represent.
The result contains the same time, since with the exact one, the time left would be a fraction of a microsecond below the requested days.

Expired links and the owner link count against the t'LinkLimits', and the owner has a higher limit, so no other holder can keep the owner from issuing links.
Only a caller whose request was authorized receives 'LinkLimitReached' or 'ArticleMissing', and the article is looked up last, so a full collection doesn’t tell whether it exists.

'openLink' replaces the hash of the presented one-time link, so it changes the same grant that the policy has checked, and the previous bearer finds none anymore.
'openedLink' derives the same bearer again and only checks whether it is valid.
-}
module Eselsohr.Store.SQLite.Links
    ( -- * Issuing links
      issueLink
    , LinkLimits (..)
    , linkLimits
    , checkIssuance
    , writeLink

      -- * Opening one-time links
    , openLink
    , openedLink
    , checkOpening
    , writeOpening
    ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection, Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Authorization (Operation (..))
import Eselsohr.Capability (GrantSnapshot (..), Scope (..))
import Eselsohr.Id (CapabilityId)
import Eselsohr.Link (LinkRequest (..), OpeningValue, proposeChild, renderLinkName)
import Eselsohr.Store (IssueResult (..), IssuedLink (..), grantView)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, bearerHash, newBearer, openedBearer, renderBearer)
import Eselsohr.Store.SQLite.Codec (StoredGrant (..), fromCapabilityBytes, toArticleBytes, toCapabilityBytes, toGrantRows, wholeMicroseconds)
import Eselsohr.Store.SQLite.Internal.Authority (authorize, authorizeAt, authorizeChild)
import Eselsohr.Store.SQLite.Internal.GrantRows (insertGrantRows)
import Eselsohr.Store.SQLite.Internal.Random (randomUuidBytes)
import Eselsohr.Store.SQLite.Internal.Transaction
import Numeric.Natural (Natural)

------------------------------------------------------------------------
-- Issuing links
------------------------------------------------------------------------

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
    bearer <- askBearer
    identifier <- liftTxIO (randomUuidBytes randomBytes) >>= checked . generated . fromCapabilityBytes
    (child, instant) <- authorizeChild $ \sampled acting -> proposeChild (wholeMicroseconds sampled) acting identifier request

    issued <- liftTxIO (randomBytes 32) >>= checked . generated . newBearer (bearerCollection bearer)
    pure (IssuanceRequest (StoredGrant child (bearerHash issued) (renderLinkName <$> requestedName request)) issued (wholeMicroseconds instant))

-- | Only a generator that returns a wrong number of bytes gives malformed values.
generated :: Either e a -> Either StoreError a
generated = first (const StoreFault)

isFull :: LinkLimits -> IssuanceRequest tx -> WriteTx tx Bool
isFull limits (IssuanceRequest child _ _) = do
    counts <- reading (`SQL.query_` "SELECT count(*) FROM capability")
    checked $ case counts of
        [Only count] -> Right (count >= toInteger limit)
        _ -> Left StoreCorrupt
  where
    -- Only the owner link is at depth zero, so only its children are at depth one.
    limit = if grantDepth (storedGrant child) == 1 then ownerLimit limits else holderLimit limits

writeLink :: IssuanceRequest tx -> WriteTx tx IssueResult
writeLink (IssuanceRequest child issued instant) = do
    bearer <- askBearer
    exists <- scopeExists (grantScope grant)
    if exists
        then do
            rows <- decoded (toGrantRows (bearerCollection bearer) child)
            writing (`insertGrantRows` rows)
            pure . Issued $ IssuedLink (renderBearer issued) instant (grantView grant)
        else pure ArticleMissing
  where
    grant = storedGrant child

scopeExists :: Scope -> WriteTx tx Bool
scopeExists = \case
    WholeCollection _ -> pure True
    OneArticle _ article -> do
        bytes <- decoded (toArticleBytes article)
        rows <- reading (\connection -> SQL.query connection "SELECT 1 FROM article WHERE id = ? LIMIT 1" (Only bytes)) :: WriteTx tx [Only Int]
        pure (not (null rows))

------------------------------------------------------------------------
-- Opening one-time links
------------------------------------------------------------------------

type role OpeningRequest nominal

-- | The grant that may be opened, and the bearer that it gets.
data OpeningRequest tx = OpeningRequest CapabilityId Bearer

openLink :: Connection -> Bearer -> IO UTCTime -> OpeningValue -> IO (Either StoreError Text)
openLink connection bearer clock value =
    runWriteTransaction connection bearer clock $ checkOpening value >>= writeOpening

checkOpening :: OpeningValue -> WriteTx tx (OpeningRequest tx)
checkOpening value = do
    bearer <- askBearer
    (actor, _) <- authorizeAt OpenOwnGrant
    OpeningRequest (grantId actor) <$> checked (generated (openedBearer bearer value))

writeOpening :: OpeningRequest tx -> WriteTx tx Text
writeOpening (OpeningRequest target opened) = do
    identifier <- decoded (toCapabilityBytes target)
    writing $ \connection -> SQL.execute connection "UPDATE capability SET token_hash = ?, one_time = 'opened' WHERE id = ?" (bearerHash opened, identifier)
    pure (renderBearer opened)

openedLink :: Connection -> Bearer -> IO UTCTime -> OpeningValue -> IO (Either StoreError Text)
openedLink connection bearer clock value = case generated (openedBearer bearer value) of
    Left err -> pure (Left err)
    Right opened -> runReadTransaction connection opened clock (renderBearer opened <$ authorize DescribeOwnGrant)
