{- |
Module      : Eselsohr.Store.SQLite.Restore
Description : Replacing a stored collection by a backup

'restoreCollection' reads a backup from a handle, and stores it as the collection that it contains.
It writes the backup to the file @restore.tmp@ in the collections directory and checks it with 'checkCopy', before it looks at the stored collection.
A backup that is incomplete, or that Eselsohr can’t have made, therefore changes nothing.

A collection that already has a file is only replaced if the caller names it.
Everyone with a link knows the identifier of a collection, so somebody could forge a backup that replaces the collection of someone else.
The replaced file can be damaged or have another schema version, but it is kept if it contains another collection.

The steps of 'replacementSteps' put the checked file in the place of the stored one.
If the process ends before or between them, the collection still has its previous contents, or already those of the backup, and the next restore removes what is left of the copy.
A previous collection that is damaged stays damaged until then, and the attempt to recover it can change it.

No other process may use a collection meanwhile, because it could damage the new file, so both functions take an t'ExclusiveLock'.
SQLite shows a program that ignores this lock only while it reads or writes.
-}
module Eselsohr.Store.SQLite.Restore
    ( RestoreError (..)
    , restoreCollection
    , replacementSteps
    ) where

import Control.Exception (IOException, bracket, catch, finally, handle, throwIO, try)
import Control.Monad (join, unless)
import Data.Bifunctor (bimap, first)
import Data.ByteString qualified as ByteString
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.SQLite.Check (CopyError, checkCopy, inOrder)
import Eselsohr.Store.SQLite.Lock (ExclusiveLock, lockedDirectory)
import Eselsohr.Store.SQLite.Open (OpenError (..), collectionPath, directoryPath, recoverCollection, storedIdentity, withExistingFile)
import System.Directory (removeFile, renameFile)
import System.FilePath ((</>))
import System.IO (Handle, hClose, hFlush)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (getSymbolicLinkStatus, ownerReadMode, ownerWriteMode, unionFileModes)
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, fdToHandle, openFd)
import System.Posix.Unistd (fileSynchronise)

-- | After every error except 'NotSynchronized', the collection has its previous contents, unless it was damaged.
data RestoreError
    = -- | The input can’t be read to its end.
      NotRead
    | -- | The copy of the backup can’t be written.
      NotWritten
    | -- | The input isn’t a complete collection.
      InvalidBackup CopyError
    | -- | The backup contains this collection, which already has a file, and nobody asked to replace it.
      AlreadyStored CollectionId
    | -- | The backup contains this collection and not the one that should be replaced.
      OtherCollection CollectionId
    | -- | Another program uses the stored collection, which is 'Busy', or it can’t be opened or written for a reason that SQLite doesn’t report as damage.
      NotRecovered OpenError
    | -- | The stored file has the name of the collection, but contains this other one.
      OtherStored CollectionId
    | -- | A file in the collections directory can’t be removed or renamed, or the directory can’t be synchronized.
      NotReplaced
    | -- | This collection was restored, but a power loss could still undo it.
      NotSynchronized CollectionId
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- Restoring
------------------------------------------------------------------------

{- | Read a backup up to the end of the input and restore it, and return the identity of its collection.
The optional identifier permits the replacement of this collection, and refuses the backup of another one.
It doesn’t require that the collection has a file.
-}
restoreCollection :: ExclusiveLock -> Maybe CollectionId -> Handle -> IO (Either RestoreError CollectionId)
restoreCollection lock replaced input = (`finally` try @IOException (removeFiles (withJournals path))) $ do
    copied <- copyBackup input path
    case copied of
        Left err -> pure (Left err)
        Right collection -> do
            stored <- exists (collectionPath (lockedDirectory lock) collection)
            case permitReplacement replaced collection stored of
                Left err -> pure (Left err)
                Right () -> (collection <$) <$> inOrder (replacementSteps lock collection)
  where
    path = copyPath lock

permitReplacement :: Maybe CollectionId -> CollectionId -> Bool -> Either RestoreError ()
permitReplacement (Just replaced) collection _ = unless (replaced == collection) (Left (OtherCollection collection))
permitReplacement Nothing collection stored = if stored then Left (AlreadyStored collection) else Right ()

-- | Something is at the path, even if it is a link without a target. A path that can’t be examined counts too.
exists :: FilePath -> IO Bool
exists path = either (not . isDoesNotExistError) (const True) <$> try (getSymbolicLinkStatus path)

copyPath :: ExclusiveLock -> FilePath
copyPath lock = directoryPath (lockedDirectory lock) </> "restore.tmp"

------------------------------------------------------------------------
-- Copying the backup
------------------------------------------------------------------------

-- | Write the backup to a new file at the path, check it, and synchronize it.
copyBackup :: Handle -> FilePath -> IO (Either RestoreError CollectionId)
copyBackup input path = handle (\(_ :: IOException) -> pure (Left NotWritten)) $ do
    -- An interrupted restore can leave a copy, and SQLite would apply a journal beside it to the new one.
    removeFiles (withJournals path)
    checked <- bracket create hClose $ \file -> do
        written <- copyInput input file
        case written of
            Left err -> pure (Left err)
            Right () -> join . bimap (const NotWritten) (first InvalidBackup) <$> withExistingFile path (checkCopy file)
    case checked of
        Left err -> pure (Left err)
        Right collection -> Right collection <$ synchronize path
  where
    create = openFd path ReadWrite flags >>= fdToHandle
    flags = defaultFileFlags{exclusive = True, creat = Just (unionFileModes ownerReadMode ownerWriteMode)}

-- | Only a failure to read is a result, because the caller handles those of the file.
copyInput :: Handle -> Handle -> IO (Either RestoreError ())
copyInput input file = do
    part <- try @IOException (ByteString.hGetSome input 65536)
    case part of
        Left _ -> pure (Left NotRead)
        Right "" -> Right () <$ hFlush file
        Right bytes -> ByteString.hPut file bytes >> copyInput input file

------------------------------------------------------------------------
-- Replacing the stored collection
------------------------------------------------------------------------

{- | Put the checked copy in the place of the stored collection. Each step relies on the success of all steps before it.

1. If the collection has a file, SQLite locks it and undoes an interrupted transaction. Without this step, the next one would damage an intact collection. The file also has to contain this collection.
2. All journals that are left are removed, because SQLite would apply them to the new file.
3. The directory is synchronized, because a power loss could otherwise bring them back beside the new file.
4. The copy gets the name of the collection.
5. The directory is synchronized again.

The function is separate from 'restoreCollection' so that tests can stop after each step.
-}
replacementSteps :: ExclusiveLock -> CollectionId -> [IO (Either RestoreError ())]
replacementSteps lock collection =
    [ replaceable collection . join <$> recoverCollection directory collection storedIdentity
    , attempt NotReplaced (removeFiles (journals path))
    , attempt NotReplaced (synchronize (directoryPath directory))
    , attempt NotReplaced (renameFile (copyPath lock) path)
    , attempt (NotSynchronized collection) (synchronize (directoryPath directory))
    ]
  where
    directory = lockedDirectory lock
    path = collectionPath directory collection

{- | Decide from the identity in the stored file whether it can be replaced.
It can if it is missing or damaged. Every other error says nothing about its contents.
-}
replaceable :: CollectionId -> Either OpenError CollectionId -> Either RestoreError ()
replaceable collection = \case
    Left Missing -> Right ()
    Left InvalidMetadata -> Right ()
    Left err -> Left (NotRecovered err)
    Right stored -> unless (stored == collection) (Left (OtherStored stored))

------------------------------------------------------------------------
-- Files
------------------------------------------------------------------------

withJournals :: FilePath -> [FilePath]
withJournals path = path : journals path

-- | The files in which SQLite looks for changes of a database: its journal, or a write-ahead log and the index of it.
journals :: FilePath -> [FilePath]
journals path = map (path <>) ["-journal", "-wal", "-shm"]

-- | Remove the files that exist.
removeFiles :: [FilePath] -> IO ()
removeFiles = mapM_ $ \path -> removeFile path `catch` \err -> unless (isDoesNotExistError err) (throwIO err)

-- | Wait until the contents of a file, or the names in a directory, are stored.
synchronize :: FilePath -> IO ()
synchronize path = bracket (openFd path ReadOnly defaultFileFlags) closeFd fileSynchronise

attempt :: RestoreError -> IO () -> IO (Either RestoreError ())
attempt err action = first (const err) <$> try @IOException action
