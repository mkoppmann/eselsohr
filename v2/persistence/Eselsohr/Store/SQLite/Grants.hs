{- |
Module      : Eselsohr.Store.SQLite.Grants
Description : Protected description of the presented grant

'describeGrant' requires only a valid chain, so expired, revoked, and unknown bearers are denied like for any other operation.
The result omits the petname, because this is the issuer’s note about the holder, and the grant’s identifier, parent, and depth, because the ancestry describes other grants.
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

data DescriptionRequest tx = DescriptionRequest GrantSnapshot UTCTime

describeGrant :: Connection -> Bearer -> IO UTCTime -> IO (Either StoreError DescribedGrant)
describeGrant connection bearer clock =
    runReadTransaction connection bearer clock $ checkDescription >>= readDescription

checkDescription :: ReadTx tx (DescriptionRequest tx)
checkDescription = uncurry DescriptionRequest <$> authorizeAt DescribeOwnGrant

readDescription :: DescriptionRequest tx -> ReadTx tx DescribedGrant
readDescription (DescriptionRequest actor instant) =
    pure (DescribedGrant instant (grantView actor))
