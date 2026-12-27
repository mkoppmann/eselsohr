{- |
Module      : Eselsohr.Store.SQLite.Links
Description : Protected issuance of links and opening of one-time links

'issueLink' returns the bearer of the new link, which exists nowhere else, because storage keeps only its hash.
Whoever predicts the bytes of the generator knows the secret, so outside of tests the generator must be the one of the operating system.

The caller chooses only what a t'LinkRequest' contains.
The operation policy decides about the whole chain with the proposed child, and the t'IssuanceRequest' seals this child and its bearer, so 'writeLink' stores exactly the grant that was checked.
The deadline is based on the sampled time without its fraction of a microsecond, which storage can’t represent, and the result contains the same time.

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

      -- * Opening one-time links
    , openLink
    , openedLink
    ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.SQLite.Simple (Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Authorization (Operation (..))
import Eselsohr.Capability (GrantSnapshot (..), Scope (..))
import Eselsohr.Id (CapabilityId, CollectionId)
import Eselsohr.Link (LinkRequest (..), OpeningValue, proposeChild, renderLinkName)
import Eselsohr.Store (IssueResult (..), IssuedLink (..), summarize)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, bearerHash, openedBearer, renderBearer)
import Eselsohr.Store.SQLite.Codec (StoredGrant (..), fromCapabilityBytes, toArticleBytes, toCapabilityBytes, toGrantRow, wholeMicroseconds)
import Eselsohr.Store.SQLite.Internal.Authority (Authorized, Holder (..), authorize, authorizeAt, authorizeChild, followedBy, runReadTransaction, runWriteTransaction)
import Eselsohr.Store.SQLite.Internal.GrantRows (insertGrantRows)
import Eselsohr.Store.SQLite.Internal.Random (randomBearer, randomId)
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

issueLink :: Holder -> LinkLimits -> (Int -> IO ByteString) -> LinkRequest -> IO (Either StoreError IssueResult)
issueLink holder limits randomBytes request =
    runWriteTransaction holder $
        checkIssuance (bearerCollection (holderBearer holder)) randomBytes request `followedBy` \issuance -> do
            full <- isFull limits issuance
            if full then pure LinkLimitReached else writeLink issuance

checkIssuance :: CollectionId -> (Int -> IO ByteString) -> LinkRequest -> Authorized WriteMode tx (IssuanceRequest tx)
checkIssuance collection randomBytes request =
    authorizeChild (randomId fromCapabilityBytes randomBytes) propose `followedBy` \(child, instant) -> do
        issued <- liftTxIO (randomBearer collection randomBytes)
        pure (IssuanceRequest (StoredGrant child (bearerHash issued) (renderLinkName <$> requestedName request)) issued (wholeMicroseconds instant))
  where
    propose sampled acting identifier = proposeChild (wholeMicroseconds sampled) acting identifier request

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
    exists <- scopeExists (grantScope grant)
    if exists
        then do
            row <- decoded (toGrantRow child)
            writing (`insertGrantRows` row)
            pure . Issued $ IssuedLink (renderBearer issued) instant (summarize grant)
        else pure ArticleMissing
  where
    grant = storedGrant child

scopeExists :: Scope -> WriteTx tx Bool
scopeExists = \case
    WholeCollection -> pure True
    OneArticle article -> do
        rows <- reading (\connection -> SQL.query connection "SELECT 1 FROM article WHERE id = ? LIMIT 1" (Only (toArticleBytes article))) :: WriteTx tx [Only Int]
        pure (not (null rows))

------------------------------------------------------------------------
-- Opening one-time links
------------------------------------------------------------------------

type role OpeningRequest nominal

-- | The grant that may be opened, and the bearer that it gets.
data OpeningRequest tx = OpeningRequest CapabilityId Bearer

openLink :: Holder -> OpeningValue -> IO (Either StoreError Text)
openLink holder value = case openedBy value (holderBearer holder) of
    Left err -> pure (Left err)
    Right opened -> runWriteTransaction holder $ checkOpening opened `followedBy` writeOpening

checkOpening :: Bearer -> Authorized WriteMode tx (OpeningRequest tx)
checkOpening opened = request <$> authorizeAt OpenOwnGrant
  where
    request (actor, _) = OpeningRequest (grantId actor) opened

writeOpening :: OpeningRequest tx -> WriteTx tx Text
writeOpening (OpeningRequest target opened) = do
    updateRow "UPDATE capability SET token_hash = ?, one_time = 'opened' WHERE id = ?" (bearerHash opened, toCapabilityBytes target)
    pure (renderBearer opened)

openedLink :: Holder -> OpeningValue -> IO (Either StoreError Text)
openedLink holder value = case openedBy value (holderBearer holder) of
    Left err -> pure (Left err)
    Right opened -> runReadTransaction holder{holderBearer = opened} (renderBearer opened <$ authorize DescribeOwnGrant)

-- | A value from a form always has the right number of bytes.
openedBy :: OpeningValue -> Bearer -> Either StoreError Bearer
openedBy value bearer = maybe (Left StoreFault) Right (openedBearer bearer value)
