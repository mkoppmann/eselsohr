{- |
Module      : Main
Description : Command entry point

Every command except @--version@ loads the configuration from the environment and locks the collections directory with "Eselsohr.Store.SQLite.Lock".
@restore@ and @cleanup@ hold this lock alone, while the others share it and can run at the same time.
A problem with the configuration, the directory, or the listener ends a command with a failing exit status, before it changes a collection, writes a backup or an export, or serves a request.

@serve@ ends with a successful status at most nine seconds after SIGTERM or SIGINT, of which running requests have six to end.
For fetching titles, it trusts the authorities whose certificates the system has at the start, or the variables @SSL_CERT_FILE@ and @SSL_CERT_DIR@ name.

A command that can’t print an owner URL fails and names the collection, because nobody can open it without this URL.
What arrived of an incomplete backup or export remains where it was written, although the command fails.
A problem with one collection doesn’t stop @backup-all@ or @cleanup@, but leads to a failing exit status.
-}
module Main (main) where

import Bluefin.IO (effIO, runEff)
import Control.Concurrent (forkIO, newEmptyMVar, readMVar, threadDelay, tryPutMVar)
import Control.Exception (IOException, try)
import Control.Monad (forM_, unless, void, when)
import Crypto.Random.Entropy (getEntropy)
import Data.Bits ((.&.))
import Data.ByteString.Lazy qualified as Lazy
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Time (getCurrentTime)
import Data.X509.CertificateStore (isEmptyCertificateStore)
import Eselsohr.BookmarkFile (renderBookmarkFile)
import Eselsohr.Config (Config (..), PublicOrigin, bearerUrl, collectionsDirectory, loadConfig, ownVariables, parsePositive, publicHost, renderConfigError, settingText)
import Eselsohr.Fetch.Connect (Connector, newConnector)
import Eselsohr.Fetch.Http (publicWeb)
import Eselsohr.Fetch.Network (systemNetwork)
import Eselsohr.Fetch.Visit (OwnHost)
import Eselsohr.Id (CollectionId, parseCollectionId, renderCollectionId)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.Runtime.Turns (newTurns)
import Eselsohr.Store.SQLite.Backup (withBackup)
import Eselsohr.Store.SQLite.BackupDirectory (backUpAll)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, renderBearer)
import Eselsohr.Store.SQLite.Cleanup (CleanupError (..), cleanUp)
import Eselsohr.Store.SQLite.Create (createCollection)
import Eselsohr.Store.SQLite.Export (allArticles)
import Eselsohr.Store.SQLite.Lock (ExclusiveLock, LockError, holdExclusiveLock, holdSharedLock)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, mkCollectionDirectory)
import Eselsohr.Store.SQLite.Reset (resetOwner)
import Eselsohr.Store.SQLite.Restore (restoreCollection)
import Eselsohr.Version (version)
import Eselsohr.Web.Server qualified as Server
import Messages
import Numeric.Natural (Natural)
import System.Directory.OsPath (doesDirectoryExist, setCurrentDirectory)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hClose, hFlush, hIsTerminalDevice, hPutStrLn, stderr, stdin, stdout)
import System.IO.Error (isFullError, isResourceVanishedError)
import System.OsPath (OsPath, unsafeEncodeUtf)
import System.OsString.Internal.Types (OsString (..))
import System.Posix.Env.PosixString (getArgs, getEnvironmentPrim)
import System.Posix.Files (fileMode, fileTypeModes, getFdStatus)
import System.Posix.IO (fdWrite, stdError, stdInput, stdOutput)
import System.Posix.Process (exitImmediately)
import System.Posix.Signals (Handler (..), installHandler, sigINT, sigTERM)
import System.X509 (getSystemCertificateStore)

main :: IO ()
main = do
    requireOutputs
    args <- map (Argument . OsString) <$> getArgs
    case args of
        ["--version"] -> putStrLn ("eselsohr " ++ version)
        ["serve"] -> awaitingStop >>= withSharedLock . serve
        ["create-collection"] -> withCollections createOwnerUrl
        ["backup", Argument identifier] -> withIdentifier identifier backup
        ["backup-all", Argument directory] | not ("-" `Text.isPrefixOf` settingText directory) -> withCollections (const (backupAll 30 directory))
        ["backup-all", "--days", Argument days, Argument directory] -> case parsePositive (settingText days) of
            Nothing -> failWith "The number of days has to be a positive whole number, such as 30."
            Just number -> withCollections (const (backupAll number directory))
        ["export", Argument identifier] -> withIdentifier identifier (withCollections . const . writeExport)
        ["reset-owner", Argument identifier] -> withIdentifier identifier (withCollections . resetOwnerUrl)
        ["restore"] -> restore Nothing
        ["restore", "--replace", Argument identifier] -> withIdentifier identifier (restore . Just)
        ["cleanup"] -> withCollectionsAlone (const (cleanup Nothing))
        ["cleanup", "--backups", Argument directory] -> withCollectionsAlone (const (cleanup (Just directory)))
        _ -> do
            hPutStrLn stderr "Usage: eselsohr serve | eselsohr create-collection | eselsohr backup COLLECTION | eselsohr backup-all [--days DAYS] DIRECTORY | eselsohr export COLLECTION | eselsohr reset-owner COLLECTION | eselsohr restore [--replace COLLECTION] | eselsohr cleanup [--backups DIRECTORY] | eselsohr --version"
            exitFailure

-- | The bytes of an argument, which are equal to a string literal in UTF-8, whatever the locale is.
newtype Argument = Argument OsString
    deriving newtype (Eq)

instance IsString Argument where
    fromString = Argument . unsafeEncodeUtf

------------------------------------------------------------------------
-- Preparing a command
------------------------------------------------------------------------

{- | Stop if standard output or standard error isn’t open for writing.

If one of them is closed, the runtime of GHC takes its descriptor for itself before this program starts, on Linux for its timer.
A handle then waits forever until it can write there, whereas a direct attempt to write nothing fails at once.
A full disk or a pipe without a reader passes, because writing there fails without waiting.

The server needs standard output too, although it prints nothing there: if standard input is closed as well, standard error can be a pipe of the runtime that accepts text, and only standard output reveals this.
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

withCollections :: (Config -> CollectionDirectory -> IO ()) -> IO ()
withCollections run = withSharedLock (\config (directory, _) -> run config directory)

withSharedLock :: (Config -> (CollectionDirectory, IO Bool) -> IO ()) -> IO ()
withSharedLock =
    withLock
        "Another command of Eselsohr is replacing or removing collections. Try again when it has ended."
        (\directory -> fmap (directory,) <$> holdSharedLock directory)

withCollectionsAlone :: (Config -> ExclusiveLock -> IO ()) -> IO ()
withCollectionsAlone = withLock "Eselsohr or one of its commands is using the collections. Stop it and try again." holdExclusiveLock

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
    variables <- ownVariables . map OsString <$> getEnvironmentPrim
    loaded <- runEff $ \io -> loadConfig variables (effIO io . doesDirectoryExist)
    case loaded of
        Left err -> failWith (renderConfigError err)
        Right config -> run config

withIdentifier :: OsString -> (CollectionId -> IO ()) -> IO ()
withIdentifier argument run = case parseCollectionId (settingText argument) of
    Left _ -> failWith "The collection has to be named by its identifier, which is the name of its file without .sqlite."
    Right collection -> run collection

-- | How many seconds a command waits for a blocked collection, longer than a request, because a missing backup is worse than a late one.
patience :: Double
patience = 10

failWith :: Text -> IO ()
failWith message = Server.writeMessage stderr message >> exitFailure

------------------------------------------------------------------------
-- Serving requests
------------------------------------------------------------------------

{- | Make SIGTERM and SIGINT end the returned wait instead of the process, and ignore the later ones.
Linux doesn’t even deliver SIGTERM to the first process of a container, unless this process handles it.
The process ends nine seconds later in any case, for example if nobody reads its messages.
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
        connector <- openWeb (publicHost (configPublicOrigin config))
        -- Requests with one link then use up to about 50 of the 200 connections, and those with several links of a collection 100.
        -- The slowest page takes about 0.2 seconds, so a wait of 5 is enough for many of them.
        turns <- newTurns 100 5000000
        Server.serve lookupEnv config (collections turns) (flip publicWeb <$> connector) (Server.writeMessage stderr) awaitStop
    case served of
        Left err -> failWith ("The server stopped: " <> Text.pack (show err))
        Right () -> pure ()
  where
    collections = CollectionHost directory inPlace getCurrentTime getEntropy (configQuota config)

{- | The connector to public websites, or 'Nothing' without a certificate of an authority.
Nearly all fetches would fail then, because almost every website uses TLS, so the add form asks for a title instead.
-}
openWeb :: OwnHost -> IO (Maybe Connector)
openWeb own = do
    found <- try @IOException getSystemCertificateStore
    case found of
        Right authorities | not (isEmptyCertificateStore authorities) -> Just <$> newConnector systemNetwork authorities getCurrentTime own reportUnknownOrigin
        _ -> Nothing <$ Server.writeMessage stderr "No certificates of trusted authorities were found, so no titles are fetched, and every new article needs one. Install them, or name their file in SSL_CERT_FILE, and start Eselsohr again. If SSL_CERT_FILE or SSL_CERT_DIR is set, the server reads only what it names."
  where
    reportUnknownOrigin = Server.writeMessage stderr "The host of ESELSOHR_PUBLIC_ORIGIN cannot be resolved. Until it can be, no titles are fetched, and new articles without one get their URL instead. This message is not repeated."

------------------------------------------------------------------------
-- Creating a collection and resetting its owner
------------------------------------------------------------------------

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
                ("Created collection " <> collection <> ". Its owner link grants full access to it and cannot be shown again:")
                ("The owner link could not be printed. Reset the owner of collection " <> collection <> " to get another link.")

resetOwnerUrl :: CollectionId -> Config -> CollectionDirectory -> IO ()
resetOwnerUrl collection config directory = do
    reset <- resetOwner getEntropy patience directory collection
    case reset of
        Left err -> failWith (resetFailure err)
        Right bearer ->
            showOwnerUrl
                (configPublicOrigin config)
                bearer
                ("All previous links to collection " <> renderCollectionId collection <> " have ended. Its new owner link grants full access to it and cannot be shown again:")
                ("The new owner link could not be printed, and all previous links to collection " <> renderCollectionId collection <> " have ended. Run the command again to get another link.")

-- | Print the owner URL after the introduction, or stop with the last message. The flush is explicit, because GHC ignores its failure at the end of the process.
showOwnerUrl :: PublicOrigin -> Bearer -> Text -> Text -> IO ()
showOwnerUrl origin bearer introduction failure = do
    printed <- try @IOException (Text.putStr (Text.unlines [introduction, "", bearerUrl origin (renderBearer bearer)]) >> hFlush stdout)
    case printed of
        Left _ -> failWith failure
        Right () -> pure ()

------------------------------------------------------------------------
-- Copying collections
------------------------------------------------------------------------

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

backupAll :: Natural -> OsPath -> CollectionDirectory -> IO ()
backupAll days target directory = do
    -- Another directory that takes this place meanwhile could lack the new backups, and would then lose old ones.
    entered <- try @IOException (setCurrentDirectory target)
    finished <- either (const (pure Nothing)) (const (backUpAll getCurrentTime patience days directory (unsafeEncodeUtf "."))) entered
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

-- | Write to standard output and close it, because some file systems report only then that something is missing, and GHC would ignore it at the end of the process.
writeOutput :: Lazy.ByteString -> IO ()
writeOutput contents = Lazy.hPut stdout contents >> hClose stdout

------------------------------------------------------------------------
-- Replacing and removing collections
------------------------------------------------------------------------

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

cleanup :: Maybe OsPath -> ExclusiveLock -> IO ()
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
