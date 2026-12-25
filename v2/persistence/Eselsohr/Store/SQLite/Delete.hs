{- |
Module      : Eselsohr.Store.SQLite.Delete
Description : Protected deletion of a whole collection

'deleteCollection' deletes every article and every grant of a collection, including the owner’s, in one write transaction.
The operation policy permits this only to the owner’s grant and to no link below it, whatever its permissions are.
All rows of the tables are deleted, because a deletion that only followed the references of the owner’s grant could leave malformed rows behind.

What remains is a file with the identity and the schema version of the collection, which counts as deleted because it stores neither grants nor articles.
Every bearer of the collection is denied from then on, like an unknown one, so nobody can add anything to it again.
An operation that began before finishes first, and one that waits for the deletion is denied.
The file is never removed here, because another request may still have it open.
-}
module Eselsohr.Store.SQLite.Delete (deleteCollection) where

import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Authorization (Operation (..))
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection)
import Eselsohr.Store.SQLite.Internal.Authority (authorize)
import Eselsohr.Store.SQLite.Internal.Transaction

type role DeletionRequest nominal

-- | A checked request, which has no inputs, because it is about everything in the file of its transaction.
data DeletionRequest tx = DeletionRequest

deleteCollection :: Connection -> Bearer -> IO UTCTime -> IO (Either StoreError ())
deleteCollection connection bearer clock =
    runWriteTransaction connection bearer clock $ checkDeletion >>= removeContents

checkDeletion :: WriteTx tx (DeletionRequest tx)
checkDeletion = do
    TxContext _ bearer _ <- askContext
    authorize (DeleteCollection (bearerCollection bearer))
    pure DeletionRequest

-- | The rows that refer to others come first; the statement for the grants also reaches those that no chain connects to the owner’s.
removeContents :: DeletionRequest tx -> WriteTx tx ()
removeContents DeletionRequest = do
    TxContext connection _ _ <- askContext
    liftTxIO $ mapM_ (SQL.execute_ connection) ["DELETE FROM capability_permission", "DELETE FROM capability", "DELETE FROM article_tag", "DELETE FROM article"]
