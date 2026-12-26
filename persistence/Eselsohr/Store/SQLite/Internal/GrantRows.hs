{- |
Module      : Eselsohr.Store.SQLite.Internal.GrantRows
Description : Insertion and deletion of grants

Neither function checks or authorizes anything, and the caller has to run them in a transaction, so that no grant is stored without its permissions.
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
    SQL.execute connection "INSERT INTO capability (id, token_hash, parent_id, scope_article_id, expires_at, depth, petname, one_time, additions_left) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)" row
    SQL.executeMany connection "INSERT INTO capability_permission (capability_id, permission) VALUES (?, ?)" permissions

{- | Delete all rows of both tables, because following the references of the owner’s grant could leave malformed rows behind.
The permissions come first, because they refer to the grants.
-}
deleteGrantRows :: Connection -> IO ()
deleteGrantRows connection = mapM_ (SQL.execute_ connection) ["DELETE FROM capability_permission", "DELETE FROM capability"]
