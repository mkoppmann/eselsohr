{- |
Module      : Eselsohr.Store.SQLite.Internal.GrantRows
Description : Insertion and deletion of grants

'insertGrantRows' stores the row of a grant and those of its permissions, for the owner grant of a new collection and for issued links.
'deleteGrantRows' deletes every grant with its permissions, for the deletion of a collection and the reset of its owner.
It deletes all rows of both tables, because following the references of the owner’s grant could leave malformed rows behind.

Neither checks or authorizes anything, and the caller has to run them in a transaction, so that no grant is stored without its permissions.
-}
module Eselsohr.Store.SQLite.Internal.GrantRows
    ( insertGrantRows
    , deleteGrantRows
    ) where

import Database.SQLite.Simple (Connection)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Store.SQLite.Codec (GrantRow, PermissionRow)

insertGrantRows :: Connection -> (GrantRow, [PermissionRow]) -> IO ()
insertGrantRows connection (row, permissions) = do
    SQL.execute connection "INSERT INTO capability (id, token_hash, parent_id, scope_article_id, expires_at, depth, petname) VALUES (?, ?, ?, ?, ?, ?, ?)" row
    SQL.executeMany connection "INSERT INTO capability_permission (capability_id, permission) VALUES (?, ?)" permissions

-- | The permissions come first, because they refer to the grants.
deleteGrantRows :: Connection -> IO ()
deleteGrantRows connection = mapM_ (SQL.execute_ connection) ["DELETE FROM capability_permission", "DELETE FROM capability"]
