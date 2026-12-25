{- |
Module      : Eselsohr.Store.SQLite.Internal.GrantRows
Description : Insertion of an encoded grant

'insertGrantRows' stores the row of a grant and those of its permissions, for the owner grant of a new collection and for issued links.
It checks and authorizes nothing, and the caller has to run it in a transaction, so that no grant is stored without its permissions.
-}
module Eselsohr.Store.SQLite.Internal.GrantRows (insertGrantRows) where

import Database.SQLite.Simple (Connection)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Store.SQLite.Codec (GrantRow, PermissionRow)

insertGrantRows :: Connection -> (GrantRow, [PermissionRow]) -> IO ()
insertGrantRows connection (row, permissions) = do
    SQL.execute connection "INSERT INTO capability (id, token_hash, parent_id, scope_article_id, expires_at, depth, petname) VALUES (?, ?, ?, ?, ?, ?, ?)" row
    SQL.executeMany connection "INSERT INTO capability_permission (capability_id, permission) VALUES (?, ?)" permissions
