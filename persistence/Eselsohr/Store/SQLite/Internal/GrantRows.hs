{-# LANGUAGE MultilineStrings #-}

{- |
Module      : Eselsohr.Store.SQLite.Internal.GrantRows
Description : Selection, insertion, and deletion of grants

Neither function checks or authorizes anything, and the caller has to run them in a transaction, so that no grant is stored without its permissions.
-}
module Eselsohr.Store.SQLite.Internal.GrantRows
    ( grantColumns
    , insertGrantRows
    , deleteGrantRows
    ) where

import Database.SQLite.Simple (Connection)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Store.SQLite.Codec (GrantRow (..))

{- | What a query of @capability@ selects for a t'GrantRow'.
A stored permission becomes an unknown one if a damaged index lists it for another grant, or if @group_concat@ would skip it, convert it, or make two of it.
The tenth row is one more than there are permissions, so a grant with more rows is malformed.
-}
grantColumns :: SQL.Query
grantColumns =
    """
    id, token_hash, parent_id, scope_article_id, expires_at, depth, petname, one_time, additions_left, (
      SELECT group_concat(iif(capability_id IS capability.id AND typeof(permission) = 'text' AND instr(permission, ' ') = 0, permission, '?'), ' ')
      FROM (SELECT capability_id, permission FROM capability_permission WHERE capability_id = capability.id LIMIT 10)
    )
    """

-- | Insert a grant with its permissions.
insertGrantRows :: Connection -> GrantRow -> IO ()
insertGrantRows connection row = do
    SQL.execute connection grant row
    SQL.executeMany connection "INSERT INTO capability_permission (capability_id, permission) VALUES (?, ?)" [(rowGrantId row, permission) | permission <- rowPermissions row]
  where
    grant =
        """
        INSERT INTO capability (id, token_hash, parent_id, scope_article_id, expires_at, depth, petname, one_time, additions_left)
        VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)
        """

{- | Delete all rows of both tables, because following the references of the owner’s grant could leave malformed rows behind.
The permissions come first, because they refer to the grants.
-}
deleteGrantRows :: Connection -> IO ()
deleteGrantRows connection = mapM_ (SQL.execute_ connection) ["DELETE FROM capability_permission", "DELETE FROM capability"]
