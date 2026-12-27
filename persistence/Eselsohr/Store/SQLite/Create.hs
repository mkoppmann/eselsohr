{- |
Module      : Eselsohr.Store.SQLite.Create
Description : Creating a collection with its owner grant

'createCollection' returns the owner t'Bearer', which exists nowhere else, because storage keeps only its hash.
The generator has to return as many bytes as it is asked for.
The secret consists of its bytes and is all that protects the collection, so outside of tests the generator must be the one of the operating system.

The schema, the identity, and the owner grant are stored in one transaction, so a collection never exists without its owner grant.
A failure or exception after the file was created removes it again.
Errors carry no identifier, path, or secret.
-}
module Eselsohr.Store.SQLite.Create
    ( CreateError (..)
    , createCollection
    , createCollectionWith
    , storeCollection
    , newOwner
    , ownerGrant
    ) where

import Control.Exception (IOException, catch, mask, onException)
import Data.ByteString (ByteString)
import Database.SQLite.Simple (Connection)
import Eselsohr.Capability (rootGrant)
import Eselsohr.Id (CapabilityId, CollectionId)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerHash)
import Eselsohr.Store.SQLite.Codec (StoredGrant (..), fromCapabilityBytes, fromCollectionBytes, toGrantRow)
import Eselsohr.Store.SQLite.Internal.Files (createPrivate, removeFiles, withJournals)
import Eselsohr.Store.SQLite.Internal.GrantRows (insertGrantRows)
import Eselsohr.Store.SQLite.Internal.Random (randomBearer, randomId)
import Eselsohr.Store.SQLite.Internal.Transaction (StoreError (..), runOperatorTransaction)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, collectionPath, withExistingFile)
import Eselsohr.Store.SQLite.Schema (installSchema)
import Eselsohr.Store.SQLite.Wait (requestWait)
import System.IO (hClose)
import System.IO.Error (isAlreadyExistsError)
import System.OsPath (OsPath)

-- | 'CollectionExists' reports an existing path, 'CreateUnavailable' a file that can’t be created or opened, and 'CreateFault' one that can’t store the collection.
data CreateError = CollectionExists | CreateUnavailable | CreateFault
    deriving stock (Eq, Show)

createCollection :: (Int -> IO ByteString) -> CollectionDirectory -> IO (Either CreateError Bearer)
createCollection randomBytes directory = do
    collection <- randomId fromCollectionBytes randomBytes
    (root, bearer) <- newOwner randomBytes collection
    fmap (bearer <$) (createCollectionWith directory collection root)

-- | Draw a new root grant and its bearer.
newOwner :: (Int -> IO ByteString) -> CollectionId -> IO (StoredGrant, Bearer)
newOwner randomBytes collection = do
    root <- randomId fromCapabilityBytes randomBytes
    bearer <- randomBearer collection randomBytes
    pure (ownerGrant root bearer, bearer)

ownerGrant :: CapabilityId -> Bearer -> StoredGrant
ownerGrant identifier bearer =
    StoredGrant
        { storedGrant = rootGrant identifier
        , storedTokenHash = bearerHash bearer
        , storedPetname = Nothing
        }

------------------------------------------------------------------------
-- Creating the file
------------------------------------------------------------------------

createCollectionWith :: CollectionDirectory -> CollectionId -> StoredGrant -> IO (Either CreateError ())
createCollectionWith directory collection root = mask $ \restore -> do
    let path = collectionPath directory collection
    created <- createExclusive path
    case created of
        Left err -> pure (Left err)
        Right () -> do
            stored <- restore (withExistingFile path (\connection -> storeCollection connection collection root)) `onException` discard path
            case stored of
                Right (Right ()) -> pure (Right ())
                Right (Left _) -> Left CreateFault <$ discard path
                Left _ -> Left CreateUnavailable <$ discard path

-- | Fail if anything, including a symbolic link, exists at the path.
createExclusive :: OsPath -> IO (Either CreateError ())
createExclusive path = (Right () <$ (createPrivate path >>= \file -> hClose file `onException` discard path)) `catch` (pure . Left . classify)
  where
    classify exception = if isAlreadyExistsError exception then CollectionExists else CreateUnavailable

-- | Remove the file and what SQLite left beside it. A failure to do so leaves the original error in place.
discard :: OsPath -> IO ()
discard path = removeFiles (withJournals path) `catch` \(_ :: IOException) -> pure ()

------------------------------------------------------------------------
-- Initializing the database
------------------------------------------------------------------------

-- | Store the schema and the owner grant, or nothing.
storeCollection :: Connection -> CollectionId -> StoredGrant -> IO (Either StoreError ())
storeCollection connection collection root = runOperatorTransaction requestWait connection $ do
    installed <- installSchema connection collection
    case toGrantRow root of
        Right row | installed -> Right <$> insertGrantRows connection row
        _ -> pure (Left StoreFault)
