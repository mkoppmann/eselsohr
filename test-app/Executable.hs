{- |
Module      : Executable
Description : Running the commands of the built executable

A command gets an environment that has only the variables of the test, and has to end within 15 seconds.
Cabal builds the executable for this suite and puts it into the search path, so the suite has to be started through Cabal.
-}
module Executable
    ( -- * Commands
      Finished (..)
    , silent
    , failed
    , damagedFile
    , inUse
    , replacing
    , run
    , runIn
    , runInto
    , runAs
    , executable
    , within
    , collectionCommands

      -- * Variables
    , dataDirectory
    , publicOrigin
    , listenAddress
    , authority

      -- * Data directories
    , withData
    , collectionFiles
    , createOwner
    , printedOwner
    , identifierOf
    , collectionFile
    , storedPath
    , someCollection
    , backUp
    , titles

      -- * Changes of a file
    , change
    , newerSchema
    , otherCollection
    , writeAheadLog
    , missingIndex
    , strayTag
    , withoutLinks

      -- * What the commands of an operator run into
    , brokenOutputs
    , withTerminal
    , releasedLate
    , awaitFile
    ) where

import Assertions (requireJust)
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.List (sort)
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Database (withConnection)
import Eselsohr.Id (renderCollectionId)
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, parseBearer)
import Eselsohr.Store.SQLite.Wait (Wait (..), requestWait)
import System.Directory (createDirectory, doesFileExist, findExecutable, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (Handle, IOMode (..), hClose, openFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Info (os)
import System.Posix.IO (closeFd, dup, fdToHandle)
import System.Posix.Terminal (openPseudoTerminal)
import System.Process (CreateProcess (..), StdStream (..), createPipe, proc, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import Test.Tasty.HUnit (assertFailure, (@?=))

------------------------------------------------------------------------
-- Commands
------------------------------------------------------------------------

data Finished = Finished
    { finishedStatus :: ExitCode
    , finishedOutput :: ByteString
    , finishedErrors :: ByteString
    }
    deriving stock (Eq, Show)

-- | A command that succeeded and wrote nothing.
silent :: Finished
silent = Finished ExitSuccess "" ""

-- | A command that ended with the status 1 and only wrote this line, to standard error.
failed :: ByteString -> Finished
failed message = Finished (ExitFailure 1) "" (message <> "\n")

-- | What a command says about an empty file, or one with another collection.
damagedFile :: ByteString
damagedFile = "The file of the collection is damaged or contains another collection. Restore a backup of this collection. If there is none and the file is empty, which an interrupted create-collection can cause, you can delete it."

-- | A command that needs the lock alone while others share it, and one that needs a share while another command holds the lock alone.
inUse, replacing :: Finished
inUse = failed "Eselsohr or one of its commands is using the collections. Stop it and try again."
replacing = failed "Another command of Eselsohr is replacing or removing collections. Try again when it has ended."

run :: [(String, String)] -> [String] -> IO Finished
run = runAs id

-- | Run a command with this data directory.
runIn :: FilePath -> [String] -> IO Finished
runIn directory = run [dataDirectory directory, publicOrigin]

-- | The same with this standard output.
runInto :: Handle -> FilePath -> [String] -> IO Finished
runInto output directory = runAs (\command -> command{std_out = UseHandle output}) [dataDirectory directory, publicOrigin]

-- | Run the executable with other streams, and return only what it writes to a pipe created here.
runAs :: (CreateProcess -> CreateProcess) -> [(String, String)] -> [String] -> IO Finished
runAs changed environment arguments = do
    command <- changed <$> executable environment arguments
    within "the executable did not end in time" . withCreateProcess command $ \_ output errors process -> do
        -- A command that writes a backup writes nothing to standard error before it, so neither stream waits for the other.
        printed <- maybe (pure "") ByteString.hGetContents output
        reported <- maybe (pure "") ByteString.hGetContents errors
        status <- waitForProcess process
        pure (Finished status printed reported)

executable :: [(String, String)] -> [String] -> IO CreateProcess
executable environment arguments = do
    found <- findExecutable "eselsohr"
    path <- maybe (assertFailure "The executable isn’t in the search path; start this suite with cabal test.") pure found
    pure (proc path arguments){env = Just environment, std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe}

-- | Fail with this message if the action takes longer than 15 seconds. A server that has to stop can take nine.
within :: String -> IO a -> IO a
within message action = timeout 15000000 action >>= maybe (assertFailure message) pure

-- | The arguments of every command that opens collections.
collectionCommands :: [[String]]
collectionCommands = [["serve"], ["create-collection"], ["backup", someCollection], ["backup-all", "."], ["export", someCollection], ["reset-owner", someCollection], ["restore"], ["cleanup"]]

------------------------------------------------------------------------
-- Variables
------------------------------------------------------------------------

dataDirectory :: FilePath -> (String, String)
dataDirectory = ("ESELSOHR_DATA_DIR",)

publicOrigin :: (String, String)
publicOrigin = ("ESELSOHR_PUBLIC_ORIGIN", "https://example.org")

listenAddress :: String -> (String, String)
listenAddress = ("ESELSOHR_LISTEN",)

-- | The server trusts only an authority of this module, so that the result doesn’t depend on the certificates of the system.
authority :: FilePath -> (String, String)
authority directory = ("SSL_CERT_FILE", directory </> "authority.pem")

------------------------------------------------------------------------
-- Data directories
------------------------------------------------------------------------

-- | Run a test with a data directory that contains an empty collections directory and the file of 'authority'.
withData :: (FilePath -> IO a) -> IO a
withData use = withSystemTempDirectory "eselsohr-executable" $ \directory -> do
    createDirectory (directory </> "collections")
    writeFile (snd (authority directory)) testAuthority
    use directory

-- | The names of the files in the collections directory, in alphabetical order.
collectionFiles :: FilePath -> IO [FilePath]
collectionFiles directory = sort <$> listDirectory (directory </> "collections")

createOwner :: FilePath -> IO Bearer
createOwner directory = do
    finished <- runIn directory ["create-collection"]
    (finishedStatus finished, finishedErrors finished) @?= (ExitSuccess, "")
    (introduction, owner) <- printedOwner finished
    introduction @?= "Created collection " <> identifierOf owner <> ". Its owner link grants full access to it and cannot be shown again:"
    pure owner

printedOwner :: Finished -> IO (ByteString, Bearer)
printedOwner finished = case Char8.lines (finishedOutput finished) of
    [introduction, "", url]
        | Just bearer <- ByteString.stripPrefix "https://example.org/b/" url ->
            (introduction,) <$> requireJust (parseBearer (decodeUtf8 bearer))
    _ -> assertFailure (show finished)

identifierOf :: (IsString text) => Bearer -> text
identifierOf = fromString . Text.unpack . renderCollectionId . bearerCollection

collectionFile :: Bearer -> FilePath
collectionFile owner = identifierOf owner <> ".sqlite"

storedPath :: FilePath -> Bearer -> FilePath
storedPath directory owner = directory </> "collections" </> collectionFile owner

-- | An identifier for which no test has a collection.
someCollection :: String
someCollection = "123e4567-e89b-42d3-a456-426614174000"

backUp :: FilePath -> Bearer -> IO ByteString
backUp directory owner = do
    finished <- runIn directory ["backup", identifierOf owner]
    (finishedStatus finished, finishedErrors finished) @?= (ExitSuccess, "")
    pure (finishedOutput finished)

-- | The titles in the file of a collection or of a backup.
titles :: FilePath -> IO [Text]
titles file = withConnection file $ \connection -> map SQL.fromOnly <$> SQL.query_ connection "SELECT title FROM article"

------------------------------------------------------------------------
-- Changes of a file
------------------------------------------------------------------------

-- | Change the file of a collection or of a backup, as another program or a damaged disk could. These are queries, because some statements return a row.
change :: FilePath -> [SQL.Statement] -> IO ()
change file statements = withConnection file $ \connection ->
    forM_ statements $ \statement -> SQL.query_ connection statement :: IO [[SQL.Value]]

newerSchema, otherCollection, writeAheadLog, missingIndex, strayTag, withoutLinks :: [SQL.Statement]
newerSchema = ["PRAGMA user_version = 2"]
-- The identifier is 'someCollection'.
otherCollection = ["UPDATE collection_meta SET collection_id = x'123e4567e89b42d3a456426614174000'"]
writeAheadLog = ["PRAGMA journal_mode = WAL"]
missingIndex = ["DROP INDEX article_tag_tag"]
strayTag = ["INSERT INTO article_tag VALUES (zeroblob(16), 'haskell')"]
-- What a deletion by the owner leaves of an empty collection.
withoutLinks = ["DELETE FROM capability_permission", "DELETE FROM capability"]

------------------------------------------------------------------------
-- What the commands of an operator run into
------------------------------------------------------------------------

-- | Outputs that accept nothing. macOS has no device that behaves like a full disk.
brokenOutputs :: [(String, (Handle -> IO Finished) -> IO Finished)]
brokenOutputs = ("a closed pipe", (closedPipe >>=)) : [("a full disk", (openFile "/dev/full" WriteMode >>=)) | os == "linux"]
  where
    closedPipe = do
        (readEnd, writeEnd) <- createPipe
        writeEnd <$ hClose readEnd

-- | Supply the inner end of a new terminal.
withTerminal :: (Handle -> IO a) -> IO a
withTerminal use = bracket openPseudoTerminal (\(outer, inner) -> closeFd outer >> closeFd inner) $ \(_, inner) -> dup inner >>= fdToHandle >>= use

-- | Run a command while something blocks it, which is released after more time than a request waits.
releasedLate :: IO () -> IO a -> IO a
releasedLate release = bracket (forkIO (threadDelay (ceiling (1.4 * waitSeconds requestWait * 1000000)) >> release)) killThread . const

-- | Wait until the file exists. Only 'within' ends the wait for one that never does.
awaitFile :: FilePath -> IO ()
awaitFile path = doesFileExist path >>= \exists -> unless exists (threadDelay 1000 >> awaitFile path)

------------------------------------------------------------------------
-- A certificate
------------------------------------------------------------------------

-- | A certificate of an authority that has issued no other one.
testAuthority :: String
testAuthority =
    unlines
        [ "-----BEGIN CERTIFICATE-----"
        , "MIIBSDCB+6ADAgECAhQ2eHvDGiAK7+wzeCsSkfFm3yqtfzAFBgMrZXAwGTEXMBUG"
        , "A1UEAwwOVGVzdCBhdXRob3JpdHkwIBcNMjYxMjI1MTgxMTIxWhgPMjEyNjEyMDEx"
        , "ODExMjFaMBkxFzAVBgNVBAMMDlRlc3QgYXV0aG9yaXR5MCowBQYDK2VwAyEA4K2b"
        , "Klz3ZwvLCnf9nM+c7j677SiHJXqrcRH05FGHIzajUzBRMB0GA1UdDgQWBBQ9Enxu"
        , "O3y3QywIyWJI24TF9e5IrzAfBgNVHSMEGDAWgBQ9EnxuO3y3QywIyWJI24TF9e5I"
        , "rzAPBgNVHRMBAf8EBTADAQH/MAUGAytlcANBANK9py+APuGbuKhsuYS5qGXZzy0E"
        , "WrCCYv08+Thx/NaS8Sconc6aHxbmrjuvsSoIFO0xnAR5AUiTv7ZSLbBOmwo="
        , "-----END CERTIFICATE-----"
        ]
