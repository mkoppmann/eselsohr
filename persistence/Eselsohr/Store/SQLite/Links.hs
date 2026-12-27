{- |
Module      : Eselsohr.Store.SQLite.Links
Description : Protected issuance of links and opening of one-time links

'issueLink' returns the bearer of the new link, which exists nowhere else, because storage keeps only its hash.
Whoever predicts the bytes of the generator knows the secret, so outside of tests the generator must be the one of the operating system.

The caller chooses only what a t'LinkRequest' contains, and the operation policy decides about the whole chain with the proposed child.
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
import Database.SQLite.Simple (Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Authorization (Operation (..))
import Eselsohr.Capability (GrantSnapshot (..), Scope (..), actingGrant, chainCheckedAt)
import Eselsohr.Link (LinkRequest (..), OpeningValue, proposeChild, renderLinkName)
import Eselsohr.Store (IssueResult (..), IssuedLink (..), summarize)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, bearerHash, openedBearer, renderBearer)
import Eselsohr.Store.SQLite.Codec (StoredGrant (..), fromCapabilityBytes, toArticleBytes, toCapabilityBytes, toGrantRow, wholeMicroseconds)
import Eselsohr.Store.SQLite.Holder (Holder (..))
import Eselsohr.Store.SQLite.Internal.Authority (permit, readAs, writeAs)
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

issueLink :: Holder -> LinkLimits -> (Int -> IO ByteString) -> LinkRequest -> IO (Either StoreError IssueResult)
issueLink holder limits randomBytes request =
    writeAs holder IssueChildren $ \chain -> do
        identifier <- liftTxIO (randomId fromCapabilityBytes randomBytes)
        let instant = wholeMicroseconds (chainCheckedAt chain)
            child = proposeChild instant (actingGrant chain) identifier request
        permit chain (IssueChild child)

        refusal limits child >>= \case
            Just refused -> pure refused
            Nothing -> do
                issued <- liftTxIO (randomBearer (bearerCollection (holderBearer holder)) randomBytes)
                row <- decoded (toGrantRow (StoredGrant child (bearerHash issued) (renderLinkName <$> requestedName request)))
                writing (`insertGrantRows` row)
                pure . Issued $ IssuedLink (renderBearer issued) instant (summarize child)

-- | The result for a link that is allowed but can’t be stored.
refusal :: LinkLimits -> GrantSnapshot -> Tx mode (Maybe IssueResult)
refusal limits child =
    isFull limits child >>= \case
        True -> pure (Just LinkLimitReached)
        False -> do
            exists <- scopeExists (grantScope child)
            pure (if exists then Nothing else Just ArticleMissing)

isFull :: LinkLimits -> GrantSnapshot -> Tx mode Bool
isFull limits child = do
    counts <- reading (`SQL.query_` "SELECT count(*) FROM capability")
    checked $ case counts of
        [Only count] -> Right (count >= toInteger limit)
        _ -> Left StoreCorrupt
  where
    -- Only the owner link is at depth zero, so only its children are at depth one.
    limit = if grantDepth child == 1 then ownerLimit limits else holderLimit limits

scopeExists :: Scope -> Tx mode Bool
scopeExists = \case
    WholeCollection -> pure True
    OneArticle article -> do
        rows <- reading (\connection -> SQL.query connection "SELECT 1 FROM article WHERE id = ? LIMIT 1" (Only (toArticleBytes article))) :: Tx mode [Only Int]
        pure (not (null rows))

------------------------------------------------------------------------
-- Opening one-time links
------------------------------------------------------------------------

openLink :: Holder -> OpeningValue -> IO (Either StoreError Text)
openLink holder value =
    writeAs holder OpenOwnGrant $ \chain -> do
        opened <- checked (openedBy value (holderBearer holder))
        updateRow "UPDATE capability SET token_hash = ?, one_time = 'opened' WHERE id = ?" (bearerHash opened, toCapabilityBytes (grantId (actingGrant chain)))
        pure (renderBearer opened)

openedLink :: Holder -> OpeningValue -> IO (Either StoreError Text)
openedLink holder value = case openedBy value (holderBearer holder) of
    Left err -> pure (Left err)
    Right opened -> readAs holder{holderBearer = opened} DescribeOwnGrant (\_ -> pure (renderBearer opened))

-- | A value from a form always has the right number of bytes.
openedBy :: OpeningValue -> Bearer -> Either StoreError Bearer
openedBy value bearer = maybe (Left StoreFault) Right (openedBearer bearer value)
