{- |
Module      : Main
Description : Command entry point

@--version@ prints the package name and version.
@serve@ loads the configuration from the environment, locks the collections directory, and runs the web server with the system clock and the random generator of the operating system.
SIGTERM or SIGINT stops it with a successful exit status after at most nine seconds, in which running requests can end.
The server fetches titles through the network of the operating system, and trusts the authorities whose certificates the system has at the start, or the variables @SSL_CERT_FILE@ and @SSL_CERT_DIR@ name.
If there are none, it reports this and runs without fetching titles.
If it can’t resolve the host of the public origin for a fetch, it reports this once.
@create-collection@ loads the same configuration, locks the same directory, creates a collection in it with the same generator, and prints its identifier and its owner URL once on standard output, formed as the public origin, @/b/@, and the owner bearer.
@backup@ takes the identifier of a collection, loads the same configuration, locks the same directory, and writes the database of 'withBackup' to standard output, unless this is a terminal.
@backup-all@ takes a directory, loads the same configuration, locks the same directory as these commands, and lets 'backUpAll' store the backups of all collections and delete those that nobody needs to go back 30 days, or the number after @--days@.
It prints nothing after a success, and a problem with one collection doesn’t stop it, but leads to a failing exit status.
@export@ takes the identifier of a collection too, loads the same configuration, locks the same directory, and writes the articles to standard output, as a file of 'renderBookmarkFile'.
@reset-owner@ starts in the same way, revokes every link to the collection with 'resetOwner', and prints its new owner URL like @create-collection@.
These six share the lock of "Eselsohr.Store.SQLite.Lock", so they can run at the same time.
@restore@ loads the same configuration, holds this lock alone, reads a backup from standard input, unless this is a terminal, stores it with 'restoreCollection', and prints the identifier of its collection.
With @--replace@ and an identifier, it may replace this collection, and restores no other one.
@cleanup@ loads the same configuration, holds this lock alone too, removes the files of deleted collections with 'Cleanup.cleanUp', and prints their identifiers.
With @--backups@ and a directory, it keeps those of which this directory contains backups.
A problem with one collection doesn’t stop it, but leads to a failing exit status.
A configuration error, a collections directory that is unusable, belongs to another user, or is locked by a command that it can’t share the lock with, or a listener that cannot be resolved or bound is reported on standard error with a failing exit status before any request is served, collection created, changed, replaced, or removed, or backup or export written.
If the owner URL cannot be printed, the command fails too and names the collection, because nobody can open it without this URL.
A backup or an export that cannot be written completely is a failure as well, but what arrived of it remains where it was written.
Paths are read as UTF-8 in every locale.
Every command stops at once if standard output or standard error isn’t open for writing, and @restore@ also if standard input isn’t open.
Other arguments produce a usage message on standard error and a failing exit status.
-}
module Main (main) where

import Bluefin.IO (effIO, runEff)
import Control.Concurrent (forkIO, newEmptyMVar, readMVar, threadDelay, tryPutMVar)
import Control.Exception (IOException, try)
import Control.Monad (forM_, unless, void, when)
import Crypto.Random.Entropy (getEntropy)
import Data.Bits ((.&.))
import Data.ByteString.Lazy qualified as Lazy
import Data.List (isPrefixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Time (getCurrentTime)
import Data.X509.CertificateStore (isEmptyCertificateStore)
import Eselsohr.BookmarkFile (renderBookmarkFile)
import Eselsohr.Config (Config (..), PublicOrigin, bearerUrl, collectionsDirectory, loadConfig, parsePositive, publicHost, renderConfigError, variablePrefix)
import Eselsohr.Fetch.Connect (Connector, newConnector)
import Eselsohr.Fetch.Http (publicWeb)
import Eselsohr.Fetch.Network (systemNetwork)
import Eselsohr.Id (CollectionId, parseCollectionId, renderCollectionId)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.Runtime.Turns (newTurns)
import Eselsohr.Store.SQLite.Backup (BackupError (..), withBackup)
import Eselsohr.Store.SQLite.BackupDirectory (BackupProblem (..), backUpAll)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, renderBearer)
import Eselsohr.Store.SQLite.Check (CopyError (..))
import Eselsohr.Store.SQLite.Cleanup (Cleaned (..), CleanupError (..), CleanupProblem, cleanUp)
import Eselsohr.Store.SQLite.Cleanup qualified as Cleanup
import Eselsohr.Store.SQLite.Create (CreateError (..), createCollection)
import Eselsohr.Store.SQLite.Export (ExportError (..), allArticles)
import Eselsohr.Store.SQLite.Lock (ExclusiveLock, LockError (..), holdExclusiveLock, holdSharedLock)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, OpenError (..), mkCollectionDirectory)
import Eselsohr.Store.SQLite.Reset (ResetError (..), resetOwner)
import Eselsohr.Store.SQLite.Restore (RestoreError (..), restoreCollection)
import Eselsohr.Version (version)
import Eselsohr.Web.Server qualified as Server
import GHC.IO.Encoding (setFileSystemEncoding)
import Numeric.Natural (Natural)
import System.Directory (doesDirectoryExist, setCurrentDirectory)
import System.Environment (getArgs, getEnvironment, lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hClose, hFlush, hIsTerminalDevice, hPutStrLn, mkTextEncoding, stderr, stdin, stdout)
import System.IO.Error (isFullError, isResourceVanishedError)
import System.Posix.Files (fileMode, fileTypeModes, getFdStatus)
import System.Posix.IO (fdWrite, stdError, stdInput, stdOutput)
import System.Posix.Process (exitImmediately)
import System.Posix.Signals (Handler (..), installHandler, sigINT, sigTERM)
import System.X509 (getSystemCertificateStore)

main :: IO ()
main = do
    requireOutputs
    -- SQLite takes every path as UTF-8. With the encoding of the locale, the lock could be in another directory than the collections.
    mkTextEncoding "UTF-8//ROUNDTRIP" >>= setFileSystemEncoding
    args <- getArgs
    case args of
        ["--version"] -> putStrLn ("eselsohr-v2 " ++ version)
        ["serve"] -> awaitingStop >>= withSharedLock . serve
        ["create-collection"] -> withCollections createOwnerUrl
        ["backup", identifier] -> withIdentifier identifier backup
        ["backup-all", directory] | not ("-" `isPrefixOf` directory) -> withCollections (const (backupAll 30 directory))
        ["backup-all", "--days", days, directory] -> case parsePositive (Text.pack days) of
            Nothing -> failWith "The number of days has to be a positive whole number, such as 30."
            Just number -> withCollections (const (backupAll number directory))
        ["export", identifier] -> withIdentifier identifier (withCollections . const . writeExport)
        ["reset-owner", identifier] -> withIdentifier identifier (withCollections . resetOwnerUrl)
        ["restore"] -> restore Nothing
        ["restore", "--replace", identifier] -> withIdentifier identifier (restore . Just)
        ["cleanup"] -> withCollectionsAlone (const (cleanup Nothing))
        ["cleanup", "--backups", directory] -> withCollectionsAlone (const (cleanup (Just directory)))
        _ -> do
            hPutStrLn stderr "Usage: eselsohr-v2 serve | eselsohr-v2 create-collection | eselsohr-v2 backup COLLECTION | eselsohr-v2 backup-all [--days DAYS] DIRECTORY | eselsohr-v2 export COLLECTION | eselsohr-v2 reset-owner COLLECTION | eselsohr-v2 restore [--replace COLLECTION] | eselsohr-v2 cleanup [--backups DIRECTORY] | eselsohr-v2 --version"
            exitFailure

{- | Stop if standard output or standard error isn’t open for writing.

If one of them is closed, the runtime of GHC takes its descriptor for itself before this program starts, on Linux for its timer.
A handle then waits forever until it can write there, whereas a direct attempt to write nothing fails at once.
A full disk or a pipe without a reader passes, because the messages themselves fail there without waiting.

The server needs standard output too, although it prints nothing there.
If standard input is closed as well, standard error can be a pipe of the runtime that accepts text, and only standard output reveals this.
-}
requireOutputs :: IO ()
requireOutputs = do
    requireOpen stdError exitFailure
    requireOpen stdOutput (failWith "Standard output is not open for writing, so nothing was done.")
  where
    requireOpen descriptor stop = do
        written <- try @IOException (fdWrite descriptor "")
        case written of
            Left err | not (isFullError err || isResourceVanishedError err) -> stop
            _ -> pure ()

{- | Stop if standard input is closed.
The runtime then uses its descriptor as well, and on Linux, a restore would wait there for a backup, or read the ticks of a timer.
The descriptors that Linux creates for a runtime are no files of any type.
The one of macOS looks like a pipe and passes, but the first attempt to read from it fails.
-}
requireInput :: IO ()
requireInput = do
    status <- try @IOException (getFdStatus stdInput)
    case status of
        Right file | fileMode file .&. fileTypeModes /= 0 -> pure ()
        _ -> failWith "Standard input is closed, so nothing was done."

-- | Run a command with the configured collections directory, whose lock it shares until it ends.
withCollections :: (Config -> CollectionDirectory -> IO ()) -> IO ()
withCollections run = withSharedLock (\config (directory, _) -> run config directory)

-- | The same with an action that tells whether the directory is still in its place.
withSharedLock :: (Config -> (CollectionDirectory, IO Bool) -> IO ()) -> IO ()
withSharedLock =
    withLock
        "Another command of Eselsohr is replacing or removing collections. Try again when it has ended."
        (\directory -> fmap (directory,) <$> holdSharedLock directory)

-- | Run a command that nothing else of Eselsohr can run beside.
withCollectionsAlone :: (Config -> ExclusiveLock -> IO ()) -> IO ()
withCollectionsAlone = withLock "Eselsohr or one of its commands is using the collections. Stop it and try again." holdExclusiveLock

-- | Take a lock of the configured collections directory for the command, or fail with the message if another command prevents it.
withLock :: Text -> (CollectionDirectory -> IO (Either LockError lock)) -> (Config -> lock -> IO ()) -> IO ()
withLock held hold run = withConfig $ \config -> do
    opened <- mkCollectionDirectory (collectionsDirectory config)
    case opened of
        Left _ -> failWith "The collections directory cannot be opened."
        Right directory -> do
            locked <- hold directory
            case locked of
                Left err -> failWith (lockFailure held err)
                Right lock -> run config lock

withConfig :: (Config -> IO ()) -> IO ()
withConfig run = do
    variables <- filter (isPrefixOf variablePrefix . fst) <$> getEnvironment
    loaded <- runEff $ \io -> loadConfig variables (effIO io . doesDirectoryExist)
    case loaded of
        Left err -> failWith (renderConfigError err)
        Right config -> run config

{- | Make SIGTERM and SIGINT end the returned wait instead of the process, and ignore the later ones.
Linux doesn’t even deliver SIGTERM to the first process of a container, unless this process handles it.
The process ends nine seconds later in any case, for example if nobody reads its messages or the disk is slow.
-}
awaitingStop :: IO (IO ())
awaitingStop = do
    stopped <- newEmptyMVar
    forM_ [sigTERM, sigINT] $ \signal -> installHandler signal (Catch (void (tryPutMVar stopped ()))) Nothing
    _ <- forkIO (readMVar stopped >> threadDelay 9000000 >> exitImmediately ExitSuccess)
    pure (readMVar stopped)

serve :: IO () -> Config -> (CollectionDirectory, IO Bool) -> IO ()
serve awaitStop config (directory, inPlace) = do
    served <- try @IOException $ do
        connector <- openWeb
        -- Requests with one link then use up to about 50 of the 200 connections, and those with several links of a collection 100.
        -- The slowest page takes about 0.2 seconds, so a wait of 5 is enough for many of them.
        turns <- newTurns 100 5000000
        Server.serve lookupEnv config (collections turns) (fmap (\found io -> publicWeb io found own) connector) (Server.writeMessage stderr) awaitStop
    case served of
        Left err -> failWith ("The server stopped: " <> Text.pack (show err))
        Right () -> pure ()
  where
    collections = CollectionHost directory inPlace getCurrentTime getEntropy (configQuota config)
    own = publicHost (configPublicOrigin config)

{- | The connector to public websites, or 'Nothing' without a certificate of an authority.

Almost every website uses TLS, so nearly all fetches would fail then, and their articles would get the URL as a title.
With 'Nothing', the add form asks for a title instead.
-}
openWeb :: IO (Maybe Connector)
openWeb = do
    found <- try @IOException getSystemCertificateStore
    case found of
        Right authorities | not (isEmptyCertificateStore authorities) -> Just <$> newConnector systemNetwork authorities getCurrentTime reportUnknownOrigin
        _ -> Nothing <$ Server.writeMessage stderr "No certificates of trusted authorities were found, so no titles are fetched, and every new article needs one. Install them, or name their file in SSL_CERT_FILE, and start Eselsohr again. If SSL_CERT_FILE or SSL_CERT_DIR is set, the server reads only what it names."
  where
    reportUnknownOrigin = Server.writeMessage stderr "The host of ESELSOHR_PUBLIC_ORIGIN cannot be resolved. Until it can be, no titles are fetched, and new articles without one get their URL instead. This message is not repeated."

createOwnerUrl :: Config -> CollectionDirectory -> IO ()
createOwnerUrl config directory = do
    created <- createCollection getEntropy directory
    case created of
        Left err -> failWith (creationFailure err)
        Right bearer -> do
            let collection = renderCollectionId (bearerCollection bearer)
            showOwnerUrl
                (configPublicOrigin config)
                bearer
                ("Created collection " <> collection <> ". Its owner URL grants full access to it and cannot be shown again:")
                ("The owner URL could not be printed. Reset the owner of collection " <> collection <> " to get another URL.")

resetOwnerUrl :: CollectionId -> Config -> CollectionDirectory -> IO ()
resetOwnerUrl collection config directory = do
    reset <- resetOwner getEntropy patience directory collection
    case reset of
        Left err -> failWith (resetFailure err)
        Right bearer ->
            showOwnerUrl
                (configPublicOrigin config)
                bearer
                ("All previous links to collection " <> renderCollectionId collection <> " have ended. Its new owner URL grants full access to it and cannot be shown again:")
                ("The new owner URL could not be printed, and all previous links to collection " <> renderCollectionId collection <> " have ended. Run the command again to get another URL.")

-- | Print the introduction and the owner URL, or stop with the last message. The flush is explicit, because GHC ignores its failure at the end of the process.
showOwnerUrl :: PublicOrigin -> Bearer -> Text -> Text -> IO ()
showOwnerUrl origin bearer introduction failure = do
    printed <- try @IOException (Text.putStr (Text.unlines [introduction, "", bearerUrl origin (renderBearer bearer)]) >> hFlush stdout)
    case printed of
        Left _ -> failWith failure
        Right () -> pure ()

withIdentifier :: String -> (CollectionId -> IO ()) -> IO ()
withIdentifier argument run = case parseCollectionId (Text.pack argument) of
    Left _ -> failWith "The collection has to be named by its identifier, which is the name of its file without .sqlite."
    Right collection -> run collection

backup :: CollectionId -> IO ()
backup collection = do
    terminal <- hIsTerminalDevice stdout
    when terminal (failWith "A backup is not text. Redirect it to a file or a pipe.")
    withCollections (const (writeBackup collection))

writeBackup :: CollectionId -> CollectionDirectory -> IO ()
writeBackup collection directory = do
    written <- withBackup patience directory collection $ \copy ->
        try @IOException (Lazy.hGetContents copy >>= writeOutput)
    case written of
        Left err -> failWith ("No backup was written. " <> backupFailure err)
        Right (Left _) -> failWith "The backup could not be written completely. Delete what was written."
        Right (Right ()) -> pure ()

backupAll :: Natural -> FilePath -> CollectionDirectory -> IO ()
backupAll days target directory = do
    -- Another directory that takes this place meanwhile could lack the new backups, and would then lose old ones.
    entered <- try @IOException (setCurrentDirectory target)
    finished <- either (const (pure Nothing)) (const (backUpAll getCurrentTime patience days directory ".")) entered
    case finished of
        Nothing -> failWith "Nothing was backed up, because the directory for the backups or the one of the collections cannot be read."
        Just [] -> pure ()
        Just problems -> mapM_ (Server.writeMessage stderr . uncurry storingFailure) problems >> exitFailure

writeExport :: CollectionId -> CollectionDirectory -> IO ()
writeExport collection directory = do
    exported <- allArticles patience directory collection
    case exported of
        Left err -> failWith ("Nothing was exported. " <> exportFailure err)
        Right articles -> do
            written <- try @IOException (writeOutput (renderBookmarkFile articles))
            case written of
                Left _ -> failWith "The articles could not be written completely. Delete what was written."
                Right () -> pure ()

-- | How many seconds a command waits for a blocked collection, longer than a request, since nobody waits for a page and a missing backup is worse than a late one.
patience :: Double
patience = 10

-- | Write to standard output and close it, because some file systems report only then that something is missing, and GHC would ignore it at the end of the process.
writeOutput :: Lazy.ByteString -> IO ()
writeOutput contents = Lazy.hPut stdout contents >> hClose stdout

restore :: Maybe CollectionId -> IO ()
restore replaced = do
    requireInput
    terminal <- hIsTerminalDevice stdin
    when terminal (failWith "A backup is not text. Redirect it from a file or a pipe.")
    withCollectionsAlone $ \_ lock -> do
        restored <- restoreCollection lock replaced stdin
        case restored of
            Left err -> failWith (restoreFailure err)
            Right collection -> do
                -- The restore succeeded, even if nobody can read this.
                void . try @IOException $ Server.writeMessage stdout ("Restored collection " <> renderCollectionId collection <> ".") >> hFlush stdout

cleanup :: Maybe FilePath -> ExclusiveLock -> IO ()
cleanup backups lock = do
    finished <- cleanUp lock backups
    case finished of
        Left NoBackups -> failWith "Nothing was removed, because the directory with the backups cannot be read."
        Left NoCollections -> failWith "No collection was removed, because the collections directory cannot be read or changed, or the file restore.tmp in it cannot be removed."
        Right results -> do
            -- The files are gone, even if nobody can read this.
            let messages = [cleanedMessage collection cleaned | (collection, Right cleaned) <- results] <> ["There are no files of deleted collections." | null results]
            void . try @IOException $ mapM_ (Server.writeMessage stdout) messages >> hFlush stdout
            let problems = [(collection, problem) | (collection, Left problem) <- results]
            mapM_ (Server.writeMessage stderr . uncurry cleanupFailure) problems
            unless (null problems) exitFailure

lockFailure :: Text -> LockError -> Text
lockFailure held = \case
    ForeignDirectory -> "The collections directory belongs to another user, and only this user can run the command."
    LockHeld -> held
    LockUnavailable -> "The file collections/lock in the data directory cannot be opened or locked."

creationFailure :: CreateError -> Text
creationFailure = \case
    CollectionExists -> "A collection file with the new identifier already exists; nothing was changed."
    CreateUnavailable -> "The collections directory cannot hold a new collection file."
    CreateFault -> "Creating the collection failed, and no collection file was kept."

backupFailure :: BackupError -> Text
backupFailure = \case
    NotOpened err -> openFailure err
    Interrupted -> "A change of the collection was interrupted. To undo it, open the collection in the browser or back it up with the command backup."
    NotCopied -> "The collection could not be copied. The command needs write access to the collections directory, space for a temporary copy there, and enough memory for another copy."
    Refused err -> copyFailure err

copyFailure :: CopyError -> Text
copyFailure = \case
    UnsupportedJournal -> "Another program has changed the collection to use a write-ahead log, which Eselsohr does not support."
    UnsupportedVersion -> openFailure UnsupportedSchema
    ForeignSchema -> "The tables of the collection differ from those that this version of Eselsohr creates."
    InvalidIdentity -> openFailure InvalidMetadata
    Deleted -> "The collection has no owner link, because its owner deleted it."
    NotDatabase -> "Its file is not a database. Restore a backup of it. If there is none and the file is empty, which an interrupted create-collection can cause, you can delete it."
    _ -> damaged

storingFailure :: CollectionId -> BackupProblem -> Text
storingFailure collection = \case
    NotBackedUp (NotOpened Missing) -> "There are backups of collection " <> name <> ", but it has no file. If its owner deleted it or you removed it, move or delete all files with its name in the directory for the backups. Otherwise, restore the newest one, which also brings back links that were revoked since then."
    NotBackedUp NotCopied -> missing "It could not be copied. The command needs write access to the directory for the backups, space for two copies there, and enough memory for another one."
    NotBackedUp err -> missing (backupFailure err)
    FileNotWritten -> missing "It could not be written to the directory for the backups."
    WrongBackupTime -> "There is a backup of collection " <> name <> " from the future, so no old one was deleted. If the clock is right now, move the backups with a wrong time to another directory."
    WrongDeletionTime -> "Collection " <> name <> " seems to have been deleted in the future or before its last backup, so no old one was deleted. If the clock is right now, set the time of the deletion to the present by running this in the data directory: touch -h collections/" <> name <> ".sqlite"
    NotDeleted -> "The old backups of collection " <> name <> " could not be deleted."
  where
    name = renderCollectionId collection
    missing reason = "There is no new backup of collection " <> name <> ". " <> reason

exportFailure :: ExportError -> Text
exportFailure = \case
    CopyFailed err -> backupFailure err
    MalformedArticle -> damaged

resetFailure :: ResetError -> Text
resetFailure = \case
    Unopened err -> unchanged (openFailure err)
    NoOwnerGrant -> unchanged ownerless
    NotStored -> unchanged "The new owner link could not be stored, because the command lacks space or write access, or because the collection is damaged."
    Unconfirmed -> "Storing the new owner link ended with an error, and all previous links to the collection may have ended. Run the command again to get a new owner URL."
  where
    unchanged reason = "The links were not changed. " <> reason

cleanedMessage :: CollectionId -> Cleaned -> Text
cleanedMessage collection = \case
    Removed -> "Removed the file of the deleted collection " <> renderCollectionId collection <> "."
    Kept -> "Kept the file of the deleted collection " <> renderCollectionId collection <> ", because there are still backups of it. Run the command again once backup-all has deleted them."

cleanupFailure :: CollectionId -> CleanupProblem -> Text
cleanupFailure collection = \case
    Cleanup.NotOpened err -> unusable (openFailure err)
    Cleanup.Refused err -> unusable (copyFailure err)
    Cleanup.NotRemoved -> "The file of the deleted collection " <> name <> " could not be removed."
  where
    name = renderCollectionId collection
    unusable reason = "There is a problem with collection " <> name <> ". " <> reason

openFailure :: OpenError -> Text
openFailure = \case
    Missing -> "There is no collection with this identifier."
    Busy -> "Another program is using the collection. Try again later."
    UnsupportedSchema -> "This version of Eselsohr does not support the schema version of the collection."
    InvalidMetadata -> "The file of the collection is damaged or contains another collection."
    _ -> "The file of the collection cannot be opened or read."

ownerless, damaged :: Text
ownerless = "The collection has no owner link, because its owner deleted it or because it is damaged."
damaged = "The collection is damaged."

restoreFailure :: RestoreError -> Text
restoreFailure = \case
    NotRead -> unchanged "The input could not be read to its end."
    NotWritten -> unchanged "The backup could not be copied. The command needs write access to the collections directory and space for the backup there."
    InvalidBackup NotDatabase -> unchanged "The input is not a backup."
    InvalidBackup WrongLength -> unchanged "The backup is incomplete or damaged."
    InvalidBackup UnsupportedVersion -> unchanged "This version of Eselsohr does not support the schema version of the backup."
    InvalidBackup UnsupportedJournal -> unchanged foreignBackup
    InvalidBackup ForeignSchema -> unchanged foreignBackup
    InvalidBackup err | err `elem` [Deleted, NoOwner] -> unchanged "The backup contains no owner link, so nobody could open the collection."
    InvalidBackup _ -> unchanged "The backup is damaged."
    AlreadyStored collection -> unchanged ("There is already a collection " <> renderCollectionId collection <> ". To replace it and lose its changes since the backup, add --replace " <> renderCollectionId collection <> ".")
    OtherCollection collection -> unchanged ("The backup contains another collection, " <> renderCollectionId collection <> ".")
    NotRecovered Busy -> unchanged "Another program is using the collection. Stop it and try again."
    NotRecovered _ -> unchanged "The present file of the collection cannot be opened, read, or written. If it is damaged, move it away together with its journal and try again."
    OtherStored collection -> unchanged ("The present file of the collection contains another one, " <> renderCollectionId collection <> ". Move it away and try again.")
    NotReplaced -> unchanged "The backup could not be put in the place of the collection. The command has to be able to remove, rename, and synchronize files in the collections directory."
    NotSynchronized collection -> "Restored collection " <> renderCollectionId collection <> ", but a power loss could undo this, because the file system did not confirm it."
  where
    unchanged reason = "Nothing was restored. " <> reason
    foreignBackup = "The input differs from the backups of this version of Eselsohr."

failWith :: Text -> IO ()
failWith message = Server.writeMessage stderr message >> exitFailure
