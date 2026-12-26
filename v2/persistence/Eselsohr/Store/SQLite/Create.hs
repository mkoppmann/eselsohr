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
    , newOwner
    , ownerGrant
    ) where

import Control.Exception (IOException, catch, mask, onException)
import Data.ByteString (ByteString)
import Data.Set qualified as Set
import Database.SQLite.Simple (Connection)
import Eselsohr.Capability (GrantSnapshot (..), Scope (..))
import Eselsohr.Id (CapabilityId, CollectionId)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerHash, newBearer)
import Eselsohr.Store.SQLite.Codec (StoredGrant (..), fromCapabilityBytes, fromCollectionBytes, toGrantRows)
import Eselsohr.Store.SQLite.Internal.GrantRows (insertGrantRows)
import Eselsohr.Store.SQLite.Internal.Random (randomUuidBytes)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, collectionPath, withExistingFile)
import Eselsohr.Store.SQLite.Schema (SchemaError (..), installSchema, withSchemaTransaction)
import System.Directory (removeFile)
import System.IO.Error (isAlreadyExistsError)
import System.Posix.Files (ownerReadMode, ownerWriteMode, unionFileModes)
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, openFd)

-- | 'CollectionExists' reports an existing path, 'CreateUnavailable' a directory that can’t hold the file, and 'CreateFault' any later failure.
data CreateError = CollectionExists | CreateUnavailable | CreateFault
    deriving stock (Eq, Show)

createCollection :: (Int -> IO ByteString) -> CollectionDirectory -> IO (Either CreateError Bearer)
createCollection randomBytes directory = do
    identifier <- randomUuidBytes randomBytes
    case fromCollectionBytes identifier of
        Left _ -> pure (Left CreateFault)
        Right collection -> do
            owner <- newOwner randomBytes collection
            case owner of
                Nothing -> pure (Left CreateFault)
                Just (root, bearer) -> fmap (bearer <$) (createCollectionWith directory collection root)

-- | Draw a new root grant and its bearer. Only a generator that returns a wrong number of bytes gives 'Nothing'.
newOwner :: (Int -> IO ByteString) -> CollectionId -> IO (Maybe (StoredGrant, Bearer))
newOwner randomBytes collection = do
    rootBytes <- randomUuidBytes randomBytes
    secret <- randomBytes 32
    pure $ case (fromCapabilityBytes rootBytes, newBearer collection secret) of
        (Right root, Right bearer) -> Just (ownerGrant collection root bearer, bearer)
        _ -> Nothing

ownerGrant :: CollectionId -> CapabilityId -> Bearer -> StoredGrant
ownerGrant collection identifier bearer =
    StoredGrant
        { storedGrant = GrantSnapshot identifier Nothing (WholeCollection collection) (Set.fromList [minBound .. maxBound]) Nothing 0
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
            result <- restore (initialize path collection root) `onException` discard path
            case result of
                Right () -> pure (Right ())
                Left err -> Left err <$ discard path

-- | Fail if anything, including a symbolic link, exists at the path.
createExclusive :: FilePath -> IO (Either CreateError ())
createExclusive path = (Right () <$ (openFd path WriteOnly flags >>= closeFd)) `catch` (pure . Left . classify)
  where
    flags = defaultFileFlags{exclusive = True, creat = Just (unionFileModes ownerReadMode ownerWriteMode)}
    classify exception = if isAlreadyExistsError exception then CollectionExists else CreateUnavailable

-- | A failure to remove the file leaves the original error in place.
discard :: FilePath -> IO ()
discard path = removeFile path `catch` \(_ :: IOException) -> pure ()

------------------------------------------------------------------------
-- Initializing the database
------------------------------------------------------------------------

initialize :: FilePath -> CollectionId -> StoredGrant -> IO (Either CreateError ())
initialize path collection root = do
    opened <- withExistingFile path $ \connection -> withSchemaTransaction connection $ do
        installed <- installSchema connection collection
        case installed of
            Left err -> pure (Left err)
            Right () -> insertRoot connection collection root
    pure $ case opened of
        Left _ -> Left CreateUnavailable
        Right (Left _) -> Left CreateFault
        Right (Right ()) -> Right ()

insertRoot :: Connection -> CollectionId -> StoredGrant -> IO (Either SchemaError ())
insertRoot connection collection root = case toGrantRows collection root of
    Left _ -> pure (Left SchemaFault)
    Right rows -> Right <$> insertGrantRows connection rows
