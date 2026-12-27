{- |
Module      : Eselsohr.Store.SQLite.Delete
Description : Protected deletion of a whole collection

The operation policy permits a deletion only to the owner’s grant and to no link below it, whatever its permissions are.

What remains is a file with the identity and the schema version of the collection, which counts as deleted because it stores neither grants nor articles.
Every bearer of the collection is denied from then on, like an unknown one, so nobody can add anything to it again.
The file is never removed here, because another request may still have it open.
-}
module Eselsohr.Store.SQLite.Delete (deleteCollection) where

import Database.SQLite.Simple qualified as SQL
import Eselsohr.Authorization (Operation (..))
import Eselsohr.Store.SQLite.Internal.Authority (Authorized, Holder, authorize, followedBy, runWriteTransaction)
import Eselsohr.Store.SQLite.Internal.GrantRows (deleteGrantRows)
import Eselsohr.Store.SQLite.Internal.Transaction

type role DeletionRequest nominal

data DeletionRequest tx = DeletionRequest

deleteCollection :: Holder -> IO (Either StoreError ())
deleteCollection holder =
    runWriteTransaction holder $ checkDeletion `followedBy` removeContents

checkDeletion :: Authorized WriteMode tx (DeletionRequest tx)
checkDeletion = DeletionRequest <$ authorize DeleteCollection

-- | The rows that refer to others come first.
removeContents :: DeletionRequest tx -> WriteTx tx ()
removeContents DeletionRequest = writing $ \connection -> do
    deleteGrantRows connection
    mapM_ (SQL.execute_ connection) ["DELETE FROM article_tag", "DELETE FROM article"]
