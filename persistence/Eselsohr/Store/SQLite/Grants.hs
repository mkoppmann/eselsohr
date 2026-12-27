{- |
Module      : Eselsohr.Store.SQLite.Grants
Description : Protected description of the presented grant

'describeGrant' requires only a valid chain, so expired, revoked, and unknown bearers are denied like for any other operation.
For an unopened grant, the result contains only its deadline and the time of the transaction.
Otherwise, it omits the petname, because this is the issuer’s note about the holder, and the grant’s identifier, parent, and depth, because the ancestry describes other grants.
-}
module Eselsohr.Store.SQLite.Grants (describeGrant) where

import Eselsohr.Authorization (Operation (..))
import Eselsohr.Capability (GrantSnapshot (..), actingGrant, chainCheckedAt, isUnopened)
import Eselsohr.Store (DescribedGrant (..), DescribedUnopened (..), GrantDescription (..), summarize)
import Eselsohr.Store.SQLite.Holder (Holder)
import Eselsohr.Store.SQLite.Internal.Authority (readAs)
import Eselsohr.Store.SQLite.Internal.Transaction

describeGrant :: Holder -> IO (Either StoreError GrantDescription)
describeGrant holder = readAs holder DescribeOwnGrant $ \chain -> do
    let grant = actingGrant chain
        instant = chainCheckedAt chain
    if isUnopened grant
        then UnopenedGrant . DescribedUnopened instant <$> checked (maybe (Left StoreCorrupt) Right (grantExpiresAt grant))
        else pure (UsableGrant (DescribedGrant instant (summarize grant)))
