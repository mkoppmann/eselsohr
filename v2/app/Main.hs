{- |
Module      : Main
Description : Command entry point

@--version@ prints the package name and version.
@serve@ loads the configuration from the environment, locks the collections directory, and runs the web server with the system clock and the random generator of the operating system until the process ends.
@create-collection@ loads the same configuration, locks the same directory, creates a collection in it with the same generator, and prints its owner URL once on standard output, formed as the public origin, @/b/@, and the owner bearer.
Both share the lock of "Eselsohr.Store.SQLite.Lock", so they can run at the same time.
A configuration error, a collections directory that is unusable, belongs to another user, or is locked by a command that needs it alone, or a listener that cannot be resolved or bound is reported on standard error with a failing exit status before any request is served or collection created.
If the owner URL cannot be printed, the command fails too and names the collection, because nobody can open it without this URL.
Paths are read as UTF-8 in every locale.
Every command stops at once if standard output or standard error isn’t open for writing.
Other arguments produce a usage message on standard error and a failing exit status.
-}
module Main (main) where

import Bluefin.IO (effIO, runEff)
import Control.Exception (IOException, try)
import Crypto.Random.Entropy (getEntropy)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Time (getCurrentTime)
import Eselsohr.Config (Config (..), PublicOrigin, bearerUrl, collectionsDirectory, loadConfig, renderConfigError)
import Eselsohr.Id (renderCollectionId)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, renderBearer)
import Eselsohr.Store.SQLite.Create (CreateError (..), createCollection)
import Eselsohr.Store.SQLite.Lock (LockError (..), holdSharedLock)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, mkCollectionDirectory)
import Eselsohr.Version (version)
import Eselsohr.Web.Server qualified as Server
import GHC.IO.Encoding (setFileSystemEncoding)
import System.Directory (doesDirectoryExist)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure)
import System.IO (hFlush, hPutStrLn, mkTextEncoding, stderr, stdout)
import System.IO.Error (isFullError, isResourceVanishedError)
import System.Posix.IO (fdWrite, stdError, stdOutput)

main :: IO ()
main = do
    requireOutputs
    -- SQLite takes every path as UTF-8. With the encoding of the locale, the lock could be in another directory than the collections.
    mkTextEncoding "UTF-8//ROUNDTRIP" >>= setFileSystemEncoding
    args <- getArgs
    case args of
        ["--version"] -> putStrLn ("eselsohr-v2 " ++ version)
        ["serve"] -> withCollections serve
        ["create-collection"] -> withCollections createOwnerUrl
        _ -> do
            hPutStrLn stderr "Usage: eselsohr-v2 serve | eselsohr-v2 create-collection | eselsohr-v2 --version"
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

-- | Run a command with the configured collections directory, whose lock it shares until it ends.
withCollections :: (Config -> CollectionDirectory -> IO ()) -> IO ()
withCollections run = withConfig $ \config -> do
    opened <- mkCollectionDirectory (collectionsDirectory config)
    case opened of
        Left _ -> failWith "The collections directory cannot be opened."
        Right directory -> do
            locked <- holdSharedLock directory
            case locked of
                Left err -> failWith (lockFailure err)
                Right () -> run config directory

withConfig :: (Config -> IO ()) -> IO ()
withConfig run = do
    loaded <- runEff $ \io -> loadConfig (effIO io . lookupEnv) (effIO io . doesDirectoryExist)
    case loaded of
        Left err -> failWith (renderConfigError err)
        Right config -> run config

serve :: Config -> CollectionDirectory -> IO ()
serve config directory = do
    served <- try @IOException (Server.serve config (CollectionHost directory getCurrentTime getEntropy (configQuota config)) Nothing (Server.writeMessage stderr))
    case served of
        Left err -> failWith ("The server stopped: " <> Text.pack (show err))
        Right () -> pure ()

createOwnerUrl :: Config -> CollectionDirectory -> IO ()
createOwnerUrl config directory = do
    created <- createCollection getEntropy directory
    case created of
        Left err -> failWith (creationFailure err)
        Right bearer -> showOwnerUrl (configPublicOrigin config) bearer

-- | Print the owner URL and flush it, because GHC ignores a failure to flush standard output at the end of the process.
showOwnerUrl :: PublicOrigin -> Bearer -> IO ()
showOwnerUrl origin bearer = do
    printed <- try @IOException (Text.putStr (ownerMessage origin bearer) >> hFlush stdout)
    case printed of
        Left _ -> failWith ("The owner URL could not be printed. Nobody can open collection " <> renderCollectionId (bearerCollection bearer) <> " without it, so delete its file if the URL did not arrive.")
        Right () -> pure ()

ownerMessage :: PublicOrigin -> Bearer -> Text
ownerMessage origin bearer =
    Text.unlines
        [ "Created a collection. Its owner URL grants full access to it and cannot be shown again:"
        , ""
        , bearerUrl origin (renderBearer bearer)
        ]

lockFailure :: LockError -> Text
lockFailure = \case
    ForeignDirectory -> "The collections directory belongs to another user, and only this user can run the command."
    LockHeld -> "Another command of Eselsohr is replacing or removing collections. Try again when it has ended."
    LockUnavailable -> "The file collections/lock in the data directory cannot be opened or locked."

creationFailure :: CreateError -> Text
creationFailure = \case
    CollectionExists -> "A collection file with the new identifier already exists; nothing was changed."
    CreateUnavailable -> "The collections directory cannot hold a new collection file."
    CreateFault -> "Creating the collection failed, and no collection file was kept."

failWith :: Text -> IO ()
failWith message = Server.writeMessage stderr message >> exitFailure
