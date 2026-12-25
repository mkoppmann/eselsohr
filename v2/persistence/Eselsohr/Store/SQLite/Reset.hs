{- |
Module      : Eselsohr.Store.SQLite.Reset
Description : Replacing the owner grant of a collection

'resetOwner' replaces all grants of a collection, also malformed ones, by a new owner grant, and returns its bearer.
It asks for no bearer, because only the operator calls it.
Both changes are committed in one transaction, so a running application denies the previous bearers afterward.
-}
module Eselsohr.Store.SQLite.Reset
    ( ResetError (..)
    , resetOwner
    ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Int (Int64)
import Database.SQLite.Simple (Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.SQLite.Bearer (Bearer)
import Eselsohr.Store.SQLite.Codec (toGrantRows)
import Eselsohr.Store.SQLite.Create (newOwner)
import Eselsohr.Store.SQLite.Internal.GrantRows (deleteGrantRows, insertGrantRows)
import Eselsohr.Store.SQLite.Internal.Transaction (StoreError (..), runOperatorTransaction)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, Connection, OpenError (..), Wait (..), withPatience)

-- | Only 'Unconfirmed' can have changed the collection.
data ResetError
    = -- | The collection can’t be opened, or was blocked for the whole time.
      Unopened OpenError
    | -- | The collection doesn’t have exactly one owner grant, because it was deleted or is damaged.
      NoOwnerGrant
    | -- | The new owner grant can’t be stored.
      NotStored
    | -- | The commit failed. The collection has either all of its previous grants or only the new one.
      Unconfirmed
    deriving stock (Eq, Show)

{- | Outside of tests, the generator must be the one of the operating system, because its bytes are the secret.
Opening and starting the transaction each wait about this many seconds, with short pauses, because writes that follow each other closely leave the collection free only for a few milliseconds.
-}
resetOwner :: (Int -> IO ByteString) -> Double -> CollectionDirectory -> CollectionId -> IO (Either ResetError Bearer)
resetOwner randomBytes seconds directory collection = do
    opened <- withPatience wait directory collection $ \connection ->
        runOperatorTransaction wait connection (replaceOwner randomBytes collection connection)
    pure $ case opened of
        Left err -> Left (Unopened err)
        Right result -> first resetError result
  where
    wait = Wait{waitSeconds = seconds, longestPause = 1000}

resetError :: StoreError -> ResetError
resetError = \case
    StoreBusy -> Unopened Busy
    StoreNotFound -> NoOwnerGrant
    StoreUnconfirmed -> Unconfirmed
    _ -> NotStored

replaceOwner :: (Int -> IO ByteString) -> CollectionId -> Connection -> IO (Either StoreError Bearer)
replaceOwner randomBytes collection connection = do
    owners <- SQL.query_ connection "SELECT count(*) FROM capability WHERE parent_id IS NULL" :: IO [Only Int64]
    if owners /= [Only 1]
        then pure (Left StoreNotFound)
        else do
            deleteGrantRows connection
            created <- newOwner randomBytes collection
            case created of
                Just (owner, bearer) | Right rows <- toGrantRows collection owner -> Right bearer <$ insertGrantRows connection rows
                _ -> pure (Left StoreFault)
