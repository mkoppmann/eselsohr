{- |
Module      : ExecutableTests
Description : Tests that start the built executable

Only the executable chooses the clock, the random generator, the streams, the exit status, and the check of the directories, and passes the configured quota to the Store, so these tests run it as an operator does, with arguments, temporary data directories, and an environment with only the variables of the test.
Cabal builds it for this suite and puts it into the search path, so the suite has to be started through Cabal.

'commandTests' check what a run prints without a command that can start, and that it leaves the data directory as it was.
'creationTests' do the same for @create-collection@, also when it fails or nobody can read its output.
'serveTests' add articles to a created collection through the running server, also up to a configured quota.
'lockTests' try which commands go together, where this process takes the exclusive lock, because no command needs it yet.
Every run ends after 'limit' at the latest.
-}
module ExecutableTests (executableTests) where

import Control.Exception (bracket)
import Control.Monad (forM, forM_, void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.List (delete, nub, sort)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (getCurrentTime)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Id (renderCollectionId)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, parseBearer, renderBearer)
import Eselsohr.Store.SQLite.Codec (fromTimestamp)
import Eselsohr.Store.SQLite.Lock (LockError (..), holdExclusiveLock)
import Eselsohr.Store.SQLite.Open (mkCollectionDirectory)
import Eselsohr.Version (version)
import Network.Socket (PortNumber, close)
import Network.Wai.Handler.Warp (openFreePort)
import RawHttp (exchange, header, rawBody, rawStatus, request)
import System.Directory (createDirectory, createDirectoryIfMissing, doesDirectoryExist, findExecutable, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (Handle, IOMode (..), hClose, openFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Info (os)
import System.Posix.Files (createNamedPipe, createSymbolicLink, ownerModes)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createPipe, getPid, proc, terminateProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

executableTests :: TestTree
executableTests = testGroup "Executable" [commandTests, creationTests, serveTests, lockTests]

------------------------------------------------------------------------
-- Commands and configuration
------------------------------------------------------------------------

commandTests :: TestTree
commandTests =
    testGroup
        "Commands and configuration"
        [ testCase "--version prints the name and the version" $ do
            run [] ["--version"] >>= (@?= Finished ExitSuccess ("eselsohr-v2 " <> Char8.pack version <> "\n") "")
        , testCase "other arguments print the usage" $ do
            let usage = "Usage: eselsohr-v2 serve | eselsohr-v2 create-collection | eselsohr-v2 --version\n"
            finished <- mapM (run []) [[], ["--help"], ["serve", "extra"], ["create-collection", "extra"], ["--version", "extra"]]
            nub finished @?= [Finished (ExitFailure 1) "" usage]
        , testCase "an unusable configuration starts nothing and creates nothing" . withSystemTempDirectory "eselsohr-executable" $ \directory -> do
            let empty = directory </> "empty"
                occupied = directory </> "occupied"
                usable = directory </> "usable"
                file = directory </> "file"
            mapM_ createDirectory [empty, occupied, usable, usable </> "collections"]
            writeFile file "kept"
            writeFile (occupied </> "collections") "kept"
            before <- contents directory

            let missing = "ESELSOHR_DATA_DIR must name an existing directory.\n"
                incomplete = "ESELSOHR_DATA_DIR must contain an existing collections directory.\n"
                rows =
                    [ ([], "ESELSOHR_DATA_DIR is not set.\n")
                    , ([dataDirectory (directory </> "absent"), publicOrigin], missing)
                    , ([dataDirectory file, publicOrigin], missing)
                    , ([dataDirectory empty, publicOrigin], incomplete)
                    , ([dataDirectory occupied, publicOrigin], incomplete)
                    , ([dataDirectory usable], "ESELSOHR_PUBLIC_ORIGIN is not set.\n")
                    , ([dataDirectory usable, ("ESELSOHR_PUBLIC_ORIGIN", "https://example.org/")], "ESELSOHR_PUBLIC_ORIGIN must be a lowercase origin such as https://example.org, without a trailing slash, path, query, fragment, or user information.\n")
                    , ([dataDirectory usable, publicOrigin, ("ESELSOHR_LISTEN", "127.0.0.1")], "ESELSOHR_LISTEN must be host:port, such as 127.0.0.1:6979 or [::1]:6979.\n")
                    , ([dataDirectory usable, publicOrigin, quota "0"], "ESELSOHR_COLLECTION_QUOTA must be a positive whole number of articles such as 5000, without a sign, leading zeros, or separators.\n")
                    ]
            forM_ rows $ \(environment, message) -> forM_ ["serve", "create-collection"] $ \command ->
                run environment [command] >>= (@?= Finished (ExitFailure 1) "" message)
            contents directory >>= (@?= before)
        , testCase "a closed output stream stops every command" . withData $ \directory -> do
            let withoutInput process = process{std_in = NoStream}
                withoutOutput process = process{std_out = NoStream}
                withoutErrors process = process{std_err = NoStream}
            forM_ [["--version"], ["create-collection"], ["serve"], []] $ \command -> do
                let stops change message =
                        runAs change [dataDirectory directory, publicOrigin] command >>= (@?= Finished (ExitFailure 1) "" message)
                stops withoutOutput "Standard output is not open for writing, so nothing was done.\n"
                mapM_ (`stops` "") [withoutErrors, withoutOutput . withoutErrors, withoutInput . withoutOutput . withoutErrors]
            listDirectory (directory </> "collections") >>= (@?= [])
        ]
  where
    -- Every path below this one, and the content of each file.
    contents path = do
        isDirectory <- doesDirectoryExist path
        if isDirectory
            then listDirectory path >>= fmap (((path, Nothing) :) . concat) . mapM (contents . (path </>)) . sort
            else (\content -> [(path, Just content)]) <$> ByteString.readFile path

------------------------------------------------------------------------
-- Creating collections
------------------------------------------------------------------------

creationTests :: TestTree
creationTests =
    testGroup
        "Creating collections"
        [ testCase "each collection has its own file and owner URL" . withData $ \directory -> do
            owners <- forM [1 :: Int, 2, 3] $ \_ -> createOwner directory

            files <- listDirectory (directory </> "collections")
            sort files @?= sort ("lock" : map collectionFile owners)
            length (nub files) @?= 4
            length (nub (map secret owners)) @?= 3
        , testCase "the locale doesn’t change the path of the data directory" . withData $ \directory -> do
            -- The executable gets no variable for the locale, so its encoding would be ASCII.
            let umlaut = directory </> "f\252r sp\228ter"
            createDirectoryIfMissing True (umlaut </> "collections")
            owner <- createOwner umlaut
            files <- listDirectory (umlaut </> "collections")
            sort files @?= sort ["lock", collectionFile owner]
        , testCase "a failed creation is an error and leaves no file" . withData $ \directory -> do
            -- SQLite opens no file with a path this long, although the file system does.
            let long = foldl (</>) directory (replicate 3 (replicate 200 'x'))
            createDirectoryIfMissing True (long </> "collections")

            run [dataDirectory long, publicOrigin] ["create-collection"] >>= (@?= Finished (ExitFailure 1) "" "The collections directory cannot hold a new collection file.\n")
            listDirectory (long </> "collections") >>= (@?= ["lock"])
        , testCase "an owner URL that cannot be printed is an error and keeps the collection" . forM_ brokenOutputs $ \(name, withOutput) -> withData $ \directory -> do
            finished <- withOutput $ \output -> runAs (\command -> command{std_out = UseHandle output}) [dataDirectory directory, publicOrigin] ["create-collection"]

            files <- listDirectory (directory </> "collections")
            case delete "lock" files of
                [file] | Just identifier <- Text.stripSuffix ".sqlite" (Text.pack file) -> do
                    let message = "The owner URL could not be printed. Nobody can open collection " <> identifier <> " without it, so delete its file if the URL did not arrive.\n"
                    (name, finished) @?= (name, Finished (ExitFailure 1) "" (encodeUtf8 message))
                _ -> assertFailure (name <> " left " <> show files)
        ]
  where
    secret = Text.takeWhileEnd (/= '.') . renderBearer

-- | Outputs that accept no text. macOS has no device that behaves like a full disk.
brokenOutputs :: [(String, (Handle -> IO Finished) -> IO Finished)]
brokenOutputs = ("a closed pipe", (closedPipe >>=)) : [("a full disk", (openFile "/dev/full" WriteMode >>=)) | os == "linux"]
  where
    closedPipe = do
        (readEnd, writeEnd) <- createPipe
        writeEnd <$ hClose readEnd

------------------------------------------------------------------------
-- Serving collections
------------------------------------------------------------------------

serveTests :: TestTree
serveTests =
    testGroup
        "Serving collections"
        [ testCase "the server adds articles with the current time and prints only its address" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            before <- getCurrentTime

            (page, finished) <- serving [] directory port $ do
                forM_ ["first", "second"] $ \name -> do
                    added <- add port owner name
                    (rawStatus added, header "Location" added) @?= (303, [path owner <> "?added"])
                exchange port (request "GET" (path owner) [] "")
            after <- getCurrentTime

            rawStatus page @?= 200
            forM_ ["first", "second"] $ \name ->
                assertBool (Char8.unpack name <> " is missing") (("href=\"https://example.com/" <> name <> "\"") `ByteString.isInfixOf` rawBody page)
            finished @?= ("", "")
            stored <- SQL.withConnection (directory </> "collections" </> collectionFile owner) $ \connection ->
                SQL.query_ connection "SELECT created_at FROM article ORDER BY url"
            let times = [before] <> map (fromTimestamp . SQL.fromOnly) stored <> [after]
            assertBool (show times) (length times == 4 && and (zipWith (<) times (drop 1 times)))
        , testCase "the server adds articles up to the configured quota" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            (statuses, _) <- serving [quota "2"] directory port $ mapM (fmap rawStatus . add port owner) ["first", "second", "third"]
            statuses @?= [303, 303, 409]
        , testCase "an occupied address stops the server" . withData $ \directory ->
            bracket openFreePort (close . snd) $ \(port, _) -> do
                finished <- run [dataDirectory directory, publicOrigin, listener (fromIntegral port)] ["serve"]
                finishedStatus finished @?= ExitFailure 1
                finishedOutput finished @?= ""
                assertBool (show finished) ("The server stopped: " `ByteString.isPrefixOf` finishedErrors finished)
        ]
  where
    path owner = "/b/" <> encodeUtf8 (renderBearer owner)
    add port owner name = do
        let body = "url=https%3A%2F%2Fexample.com%2F" <> name <> "&title=" <> name
        exchange port (request "POST" (path owner <> "/add") ["Content-Length: " <> Char8.pack (show (ByteString.length body))] body)

-- | Start the server with these additional variables, use it, and return what it wrote to standard output and standard error after its start message.
serving :: [(String, String)] -> FilePath -> PortNumber -> IO a -> IO (a, (ByteString, ByteString))
serving = servingUntil terminateProcess

-- | The same with another way to end the server.
servingUntil :: (ProcessHandle -> IO ()) -> [(String, String)] -> FilePath -> PortNumber -> IO a -> IO (a, (ByteString, ByteString))
servingUntil end variables directory port use = do
    command <- executable ([dataDirectory directory, publicOrigin, listener port] <> variables) ["serve"]
    within "the server did not end in time" . withCreateProcess command $ \_ output errors process -> case (output, errors) of
        (Just output', Just errors') -> do
            started <- within "the server did not start in time" (Char8.hGetLine errors')
            started @?= "Eselsohr listens on 127.0.0.1:" <> Char8.pack (show port) <> " for https://example.org."
            result <- use
            end process
            _ <- waitForProcess process
            written <- (,) <$> ByteString.hGetContents output' <*> ByteString.hGetContents errors'
            pure (result, written)
        _ -> assertFailure "the server has no pipes"

-- | A port that was free a moment ago.
freePort :: IO PortNumber
freePort = do
    (port, reserved) <- openFreePort
    fromIntegral port <$ close reserved

------------------------------------------------------------------------
-- Locking the collections directory
------------------------------------------------------------------------

lockTests :: TestTree
lockTests =
    testGroup
        "Locking the collections directory"
        [ testCase "a command that holds the lock alone stops all others" . withData $ \directory -> do
            _ <- createOwner directory
            before <- stored directory
            holdAlone directory >>= (@?= Right ())

            -- The server would report the occupied address if it tried to listen.
            bracket openFreePort (close . snd) $ \(port, _) -> forM_ ["serve", "create-collection"] $ \command -> do
                finished <- run [dataDirectory directory, publicOrigin, listener (fromIntegral port)] [command]
                finished @?= Finished (ExitFailure 1) "" "Another command of Eselsohr is replacing or removing collections. Try again when it has ended.\n"
            stored directory >>= (@?= before)
        , testCase "a server lets other commands share the lock until it is killed" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            _ <- servingUntil kill [] directory port $ do
                second <- createOwner directory
                another <- freePort
                (statuses, _) <- serving [] directory another $ mapM (fmap rawStatus . uncurry visit) [(port, second), (another, owner)]
                statuses @?= [200, 200]
                -- The other commands have ended, so only the first server still holds the lock.
                holdAlone directory >>= (@?= Left LockHeld)
            holdAlone directory >>= (@?= Right ())
        , testCase "two data directories with the same collections share the lock" . withData $ \directory -> do
            let other = directory </> "other"
            createDirectory other
            createSymbolicLink (directory </> "collections") (other </> "collections")
            holdAlone directory >>= (@?= Right ())
            finished <- run [dataDirectory other, publicOrigin] ["create-collection"]
            finishedStatus finished @?= ExitFailure 1
            listDirectory (directory </> "collections") >>= (@?= ["lock"])
        , testCase "a named pipe in the place of the lock file stops every command" . withData $ \directory -> do
            -- If a command waited for a writer, only its parent could end it, which is why this is no test of the function.
            createNamedPipe (directory </> "collections" </> "lock") ownerModes
            forM_ ["serve", "create-collection"] $ \command ->
                run [dataDirectory directory, publicOrigin] [command] >>= (@?= Finished (ExitFailure 1) "" "The file collections/lock in the data directory cannot be opened or locked.\n")
            listDirectory (directory </> "collections") >>= (@?= ["lock"])
        ]
  where
    visit port owner = exchange port (request "GET" ("/b/" <> encodeUtf8 (renderBearer owner)) [] "")
    kill process = getPid process >>= mapM_ (signalProcess sigKILL)

    -- The files of the collections. While this process holds the lock, it can’t read the lock file.
    stored directory = do
        files <- filter (/= "lock") . sort <$> listDirectory (directory </> "collections")
        forM files $ \file -> (file,) <$> ByteString.readFile (directory </> "collections" </> file)

-- | Hold the lock alone in this process, which never releases it.
holdAlone :: FilePath -> IO (Either LockError ())
holdAlone directory = do
    collections <- mkCollectionDirectory (directory </> "collections") >>= either (assertFailure . show) pure
    void <$> holdExclusiveLock collections

------------------------------------------------------------------------
-- Running the executable
------------------------------------------------------------------------

data Finished = Finished
    { finishedStatus :: ExitCode
    , finishedOutput :: ByteString
    , finishedErrors :: ByteString
    }
    deriving stock (Eq, Show)

-- | Run the executable to its end with these environment variables and arguments.
run :: [(String, String)] -> [String] -> IO Finished
run = runAs id

-- | Run the executable with other streams. Only what it writes to a pipe created here is returned.
runAs :: (CreateProcess -> CreateProcess) -> [(String, String)] -> [String] -> IO Finished
runAs change environment arguments = do
    command <- change <$> executable environment arguments
    within "the executable did not end in time" . withCreateProcess command $ \_ output errors process -> do
        -- Neither stream gets more than a few lines, which fit into the buffer of a pipe.
        printed <- maybe (pure "") ByteString.hGetContents output
        reported <- maybe (pure "") ByteString.hGetContents errors
        status <- waitForProcess process
        pure (Finished status printed reported)

-- | The process of the built executable, whose standard streams are pipes.
executable :: [(String, String)] -> [String] -> IO CreateProcess
executable environment arguments = do
    found <- findExecutable "eselsohr-v2"
    path <- maybe (assertFailure "The executable isn’t in the search path; start this suite with cabal test.") pure found
    pure (proc path arguments){env = Just environment, std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe}

-- | Fail with this message if the action takes longer than 'limit'.
within :: String -> IO a -> IO a
within message action = timeout limit action >>= maybe (assertFailure message) pure

-- | Ten seconds in microseconds.
limit :: Int
limit = 10000000

-- | Run a test with a data directory that contains an empty collections directory.
withData :: (FilePath -> IO a) -> IO a
withData use = withSystemTempDirectory "eselsohr-executable" $ \directory -> do
    createDirectory (directory </> "collections")
    use directory

-- | Create a collection with the command and return the bearer in the owner URL that it prints.
createOwner :: FilePath -> IO Bearer
createOwner directory = do
    finished <- run [dataDirectory directory, publicOrigin] ["create-collection"]
    (finishedStatus finished, finishedErrors finished) @?= (ExitSuccess, "")
    case Char8.lines (finishedOutput finished) of
        ["Created a collection. Its owner URL grants full access to it and cannot be shown again:", "", url]
            | Just bearer <- ByteString.stripPrefix "https://example.org/b/" url ->
                either (assertFailure . show) pure (parseBearer (Text.pack (Char8.unpack bearer)))
        _ -> assertFailure (show finished)

collectionFile :: Bearer -> FilePath
collectionFile owner = Text.unpack (renderCollectionId (bearerCollection owner)) <> ".sqlite"

dataDirectory :: FilePath -> (String, String)
dataDirectory = ("ESELSOHR_DATA_DIR",)

publicOrigin :: (String, String)
publicOrigin = ("ESELSOHR_PUBLIC_ORIGIN", "https://example.org")

quota :: String -> (String, String)
quota = ("ESELSOHR_COLLECTION_QUOTA",)

listener :: PortNumber -> (String, String)
listener port = ("ESELSOHR_LISTEN", "127.0.0.1:" <> show port)
