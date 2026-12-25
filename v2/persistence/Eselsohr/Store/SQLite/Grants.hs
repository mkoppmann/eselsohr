{- |
Module      : Eselsohr.Store.SQLite.Grants
Description : Protected description of the presented grant

'describeGrant' tells the holder of a presented bearer what its grant permits.
It runs in a deferred read transaction, loads the bearer's grant and ancestry, samples the clock once, and requires only a valid chain, so expired, revoked, and unknown bearers are denied like any other operation.

The result is the sampled time and a t'GrantView' of effective permissions, scope, expiration, and what a link below the grant can permit.
It omits the grant's identifier, parent, depth, and petname, because the petname is the issuer's note about the holder and the ancestry describes other grants.
-}
module Eselsohr.Store.SQLite.Grants (describeGrant) where

import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection)
import Eselsohr.Authorization (Operation (..))
import Eselsohr.Capability (GrantSnapshot)
import Eselsohr.Store (DescribedGrant (..), grantView)
import Eselsohr.Store.SQLite.Bearer (Bearer)
import Eselsohr.Store.SQLite.Internal.Authority (authorizeAt)
import Eselsohr.Store.SQLite.Internal.Transaction

type role DescriptionRequest nominal

-- | The acting grant that the check authorized and the time of this check, for use in the same transaction only.
data DescriptionRequest tx = DescriptionRequest GrantSnapshot UTCTime

describeGrant :: Connection -> Bearer -> IO UTCTime -> IO (Either StoreError DescribedGrant)
describeGrant connection bearer clock =
    runReadTransaction connection bearer clock $ checkDescription >>= readDescription

checkDescription :: ReadTx tx (DescriptionRequest tx)
checkDescription = uncurry DescriptionRequest <$> authorizeAt DescribeOwnGrant

-- | The view of the acting grant that the request's transaction authorized.
readDescription :: DescriptionRequest tx -> ReadTx tx DescribedGrant
readDescription (DescriptionRequest actor instant) =
    pure (DescribedGrant instant (grantView actor))
