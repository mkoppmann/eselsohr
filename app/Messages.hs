{- |
Module      : Messages
Description : What the commands tell the operator about problems and removed files
-}
module Messages
    ( -- * Locking the collections
      sharingFailure
    , takingFailure

      -- * Creating a collection and resetting its owner
    , creationFailure
    , resetFailure

      -- * Copying collections
    , backupFailure
    , storingFailure
    , exportFailure

      -- * Replacing and removing collections
    , restoreFailure
    , cleanupFailure
    , cleanedMessage
    , unusableMessage
    ) where

import Data.Text (Text)
import Eselsohr.Id (CollectionId, renderCollectionId)
import Eselsohr.Store.SQLite.Backup (BackupError (..))
import Eselsohr.Store.SQLite.BackupDirectory (BackupProblem (..))
import Eselsohr.Store.SQLite.Check (CopyError (..))
import Eselsohr.Store.SQLite.Cleanup (Cleaned (..), CleanupError (..), CleanupProblem)
import Eselsohr.Store.SQLite.Cleanup qualified as Cleanup
import Eselsohr.Store.SQLite.Create (CreateError (..))
import Eselsohr.Store.SQLite.Export (ExportError (..))
import Eselsohr.Store.SQLite.Lock (LockError (..))
import Eselsohr.Store.SQLite.Open (OpenError (..))
import Eselsohr.Store.SQLite.Reset (ResetError (..))
import Eselsohr.Store.SQLite.Restore (RestoreError (..))

------------------------------------------------------------------------
-- Locking the collections
------------------------------------------------------------------------

sharingFailure, takingFailure :: LockError -> Text
sharingFailure = lockFailure "Another command of Eselsohr is replacing or removing collections. Try again when it has ended."
takingFailure = lockFailure "Eselsohr or one of its commands is using the collections. Stop it and try again."

lockFailure :: Text -> LockError -> Text
lockFailure held = \case
    ForeignDirectory -> "The collections directory belongs to another user, and only this user can run the command."
    LockHeld -> held
    LockUnavailable -> "The file collections/lock in the data directory cannot be opened or locked."

------------------------------------------------------------------------
-- Creating a collection and resetting its owner
------------------------------------------------------------------------

creationFailure :: CreateError -> Text
creationFailure = \case
    CollectionExists -> "A collection file with the new identifier already exists; nothing was changed."
    CreateUnavailable -> "The collections directory cannot hold a new collection file."
    CreateFault -> "Creating the collection failed, and no collection file was kept."

resetFailure :: ResetError -> Text
resetFailure = \case
    Unopened err -> unchanged (openFailure err)
    NoOwnerGrant -> unchanged ownerless
    NotStored -> unchanged "The new owner link could not be stored, because the command lacks space or write access, or because the collection is damaged."
    Unconfirmed -> "Storing the new owner link ended with an error, and all previous links to the collection may have ended. Run the command again to get a new one."
  where
    unchanged reason = "The links were not changed. " <> reason

------------------------------------------------------------------------
-- Copying collections
------------------------------------------------------------------------

backupFailure :: BackupError -> Text
backupFailure err = "No backup was written. " <> uncopied err

-- | Why there is no copy of a collection.
uncopied :: BackupError -> Text
uncopied = \case
    NotOpened err -> openFailure err
    Interrupted -> "A change of the collection was interrupted. To undo it, open the collection in the browser or back it up with the command backup."
    NotCopied -> "The collection could not be copied. The command needs write access to the collections directory, space for a temporary copy there, and enough memory for another copy."
    Refused err -> copyFailure err

storingFailure :: CollectionId -> BackupProblem -> Text
storingFailure collection = \case
    NotBackedUp (NotOpened Missing) -> "There are backups of collection " <> name <> ", but it has no file. If its owner deleted it or you removed it, move or delete all files with its name in the directory for the backups. Otherwise, restore the newest one, which also brings back links that were revoked since then."
    NotBackedUp NotCopied -> missing "It could not be copied. The command needs write access to the directory for the backups, space for two copies there, and enough memory for another one."
    NotBackedUp err -> missing (uncopied err)
    FileNotWritten -> missing "It could not be written to the directory for the backups. If another backup of it began in the same second, run the command again."
    WrongBackupTime -> "There is a backup of collection " <> name <> " from the future, so no old one was deleted. If the clock is right now, move the backups with a wrong time to another directory."
    WrongDeletionTime -> "Collection " <> name <> " seems to have been deleted in the future or before its last backup, so no old one was deleted. If the clock is right now, set the time of the deletion to the present by running this in the data directory: touch -h collections/" <> name <> ".sqlite"
    NotDeleted -> "The old backups of collection " <> name <> " could not be deleted."
  where
    name = renderCollectionId collection
    missing reason = "There is no new backup of collection " <> name <> ". " <> reason

exportFailure :: ExportError -> Text
exportFailure err =
    "Nothing was exported. " <> case err of
        CopyFailed reason -> uncopied reason
        MalformedArticle -> damaged

------------------------------------------------------------------------
-- Replacing and removing collections
------------------------------------------------------------------------

restoreFailure :: RestoreError -> Text
restoreFailure = \case
    NotRead -> unchanged "The input could not be read to its end."
    NotWritten -> unchanged "The backup could not be copied. The command needs write access to the collections directory and space for the backup there."
    InvalidBackup err -> unchanged (invalidBackup err)
    AlreadyStored collection -> unchanged ("There is already a collection " <> renderCollectionId collection <> ". To replace it and lose its changes since the backup, add --replace " <> renderCollectionId collection <> ".")
    OtherCollection collection -> unchanged ("The backup contains another collection, " <> renderCollectionId collection <> ".")
    NotRecovered Busy -> unchanged "Another program is using the collection. Stop it and try again."
    NotRecovered _ -> unchanged "The present file of the collection cannot be opened, read, or written. If it is damaged, move it away together with its journal and try again."
    OtherStored collection -> unchanged ("The present file of the collection contains another one, " <> renderCollectionId collection <> ". Move it away and try again.")
    NotReplaced -> unchanged "The backup could not be put in the place of the collection. The command has to be able to remove, rename, and synchronize files in the collections directory."
    NotSynchronized collection -> "Restored collection " <> renderCollectionId collection <> ", but a power loss could undo this, because the file system did not confirm it."
  where
    unchanged reason = "Nothing was restored. " <> reason

invalidBackup :: CopyError -> Text
invalidBackup = \case
    NotDatabase -> "The input is not a backup."
    WrongLength -> "The backup is incomplete or damaged."
    UnsupportedVersion -> "This version of Eselsohr does not support the schema version of the backup."
    UnsupportedJournal -> differing
    ForeignSchema -> differing
    Deleted -> withoutOwner
    NoOwner -> withoutOwner
    InvalidIdentity -> broken
    Damaged -> broken
    MisplacedGrant -> broken
  where
    differing = "The input differs from the backups of this version of Eselsohr."
    withoutOwner = "The backup contains no owner link, so nobody could open the collection."
    broken = "The backup is damaged."

cleanupFailure :: CleanupError -> Text
cleanupFailure = \case
    NoBackups -> "Nothing was removed, because the directory with the backups cannot be read."
    NoCollections -> "No collection was removed, because the collections directory cannot be read or changed, or the file restore.tmp in it cannot be removed."

cleanedMessage :: CollectionId -> Cleaned -> Text
cleanedMessage collection = \case
    Removed -> "Removed the file of the deleted collection " <> renderCollectionId collection <> "."
    Kept -> "Kept the file of the deleted collection " <> renderCollectionId collection <> ", because there are still backups of it. Run the command again once backup-all has deleted them."

unusableMessage :: CollectionId -> CleanupProblem -> Text
unusableMessage collection = \case
    Cleanup.NotOpened err -> unusable (openFailure err)
    Cleanup.Refused err -> unusable (copyFailure err)
    Cleanup.NotRemoved -> "The file of the deleted collection " <> name <> " could not be removed."
  where
    name = renderCollectionId collection
    unusable reason = "There is a problem with collection " <> name <> ". " <> reason

------------------------------------------------------------------------
-- Unusable collections
------------------------------------------------------------------------

openFailure :: OpenError -> Text
openFailure = \case
    Missing -> "There is no collection with this identifier."
    Busy -> "Another program is using the collection. Try again later."
    UnsupportedSchema -> "This version of Eselsohr does not support the schema version of the collection."
    InvalidMetadata -> "The file of the collection is damaged or contains another collection. " <> replacementAdvice
    Unavailable -> unreadable
    DatabaseFault -> unreadable
  where
    unreadable = "The file of the collection cannot be opened or read."

copyFailure :: CopyError -> Text
copyFailure = \case
    UnsupportedJournal -> "Another program has changed the collection to use a write-ahead log, which Eselsohr does not support."
    UnsupportedVersion -> openFailure UnsupportedSchema
    ForeignSchema -> "The tables of the collection differ from those that this version of Eselsohr creates."
    InvalidIdentity -> openFailure InvalidMetadata
    Deleted -> "The collection has no owner link, because its owner deleted it."
    NotDatabase -> "Its file is not a database. " <> replacementAdvice
    WrongLength -> damaged
    Damaged -> damaged
    NoOwner -> damaged
    MisplacedGrant -> damaged

replacementAdvice :: Text
replacementAdvice = "Restore a backup of this collection. If there is none and the file is empty, which an interrupted create-collection can cause, you can delete it."

ownerless, damaged :: Text
ownerless = "The collection has no owner link, because its owner deleted it or because it is damaged."
damaged = "The collection is damaged."
