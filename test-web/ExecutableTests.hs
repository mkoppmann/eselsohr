{- |
Module      : ExecutableTests
Description : Tests that start the built executable

Only the executable chooses the clock, the random generator, the streams, the exit status, and the check of the directories, and passes the quota on, so these tests run it as an operator does, with an environment that has only the variables of the test.
Cabal builds it for this suite and puts it into the search path, so the suite has to be started through Cabal.

The server trusts only an authority of this module, so that the result doesn’t depend on the certificates of the system.
In 'lockTests', this process takes the exclusive lock, because no command holds it for long.
Every run ends after 'limit' at the latest.
-}
module ExecutableTests (executableTests) where

import Control.Concurrent (forkFinally, forkIO, killThread, newEmptyMVar, putMVar, readMVar, takeMVar, threadDelay, threadWaitRead, tryPutMVar)
import Control.Exception (bracket, bracketOnError, throwIO, tryJust)
import Control.Monad (forM, forM_, forever, guard, replicateM, replicateM_, unless, void, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Base64.URL qualified as Base64
import Data.ByteString.Char8 qualified as Char8
import Data.Char (toUpper)
import Data.List (delete, nub, sort)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (addUTCTime, getCurrentTime, nominalDay)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Id (parseCollectionId, renderCollectionId)
import Eselsohr.Store.SQLite.Backup (lockShared)
import Eselsohr.Store.SQLite.BackupDirectory (BackupFile (..), Completeness (..), backupFileName, parseBackupFileName)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, bearerHash, newBearer, parseBearer, renderBearer)
import Eselsohr.Store.SQLite.Codec (fromTimestamp)
import Eselsohr.Store.SQLite.Lock (LockError (..), holdExclusiveLock)
import Eselsohr.Store.SQLite.Open (Wait (..), mkCollectionDirectory, requestWait)
import Network.Socket (Family (..), PortNumber, SockAddr (..), Socket, SocketType (..), bind, close, connect, defaultProtocol, listen, socket, tupleToHostAddress, withFdSocket)
import Network.Wai.Handler.Warp (openFreePort)
import Paths (filePath, osPath)
import RawHttp (Exchange (..), exchange, exchangeLate, exchangeMaybe, exchangeThrough, header, request)
import System.Directory (copyFile, createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, listDirectory, removeDirectory, removeFile, renameDirectory, renameFile, setModificationTime)
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (Handle, IOMode (..), hClose, hFlush, openFile)
import System.IO.Error (isDoesNotExistError, isFullError, isResourceVanishedError)
import System.IO.Temp (withSystemTempDirectory)
import System.Info (os)
import System.Posix.Files (accessModes, createNamedPipe, createSymbolicLink, fileMode, getFileStatus, intersectFileModes, ownerExecuteMode, ownerModes, ownerReadMode, setFileMode, unionFileModes)
import System.Posix.IO (FdOption (..), closeFd, defaultFileFlags, dup, fdToHandle, openFd, queryFdOption, setFdOption)
import System.Posix.IO qualified as Posix
import System.Posix.Signals (Signal, sigINT, sigKILL, sigTERM, signalProcess)
import System.Posix.Terminal (openPseudoTerminal)
import System.Posix.Types (Fd (..))
import System.Posix.User (getEffectiveUserID)
import System.Process (CmdSpec (..), CreateProcess (..), ProcessHandle, StdStream (..), createPipe, getPid, getProcessExitCode, proc, readCreateProcess, terminateProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

executableTests :: TestTree
executableTests = testGroup "Executable" [commandTests, creationTests, serveTests, stopTests, backupTests, storedBackupTests, exportTests, resetTests, restoreTests, cleanupTests, lockTests]

------------------------------------------------------------------------
-- Commands and configuration
------------------------------------------------------------------------

commandTests :: TestTree
commandTests =
    testGroup
        "Commands and configuration"
        [ testCase "--version prints the name and the version" $ do
            run [] ["--version"] >>= (@?= Finished ExitSuccess "eselsohr 2.0.0\n" "")
        , testCase "other arguments print the usage" $ do
            let usage = "Usage: eselsohr serve | eselsohr create-collection | eselsohr backup COLLECTION | eselsohr backup-all [--days DAYS] DIRECTORY | eselsohr export COLLECTION | eselsohr reset-owner COLLECTION | eselsohr restore [--replace COLLECTION] | eselsohr cleanup [--backups DIRECTORY] | eselsohr --version\n"
            finished <- mapM (run []) [[], ["--help"], ["serve", "extra"], ["create-collection", "extra"], ["backup"], ["backup", someCollection, "extra"], ["backup-all"], ["backup-all", "--days"], ["backup-all", "--days", "30"], ["backup-all", "directory", "extra"], ["backup-all", "--days", "30", "directory", "extra"], ["export"], ["export", someCollection, "extra"], ["reset-owner"], ["reset-owner", someCollection, "extra"], ["restore", someCollection], ["restore", "--replace"], ["restore", "--replace", someCollection, "extra"], ["cleanup", "directory"], ["cleanup", "--backups"], ["cleanup", "--backups", "directory", "extra"], ["--version", "extra"]]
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
                unknown = "ESELSOHR_COLECTION_QUOTA is not a variable of Eselsohr. It reads only these: ESELSOHR_DATA_DIR, ESELSOHR_LISTEN, ESELSOHR_PUBLIC_ORIGIN, ESELSOHR_COLLECTION_QUOTA.\n"
                rows =
                    [ ([], "ESELSOHR_DATA_DIR is not set.\n")
                    , ([dataDirectory usable, publicOrigin, ("ESELSOHR_COLECTION_QUOTA", "20000")], unknown)
                    , ([dataDirectory (directory </> "absent"), publicOrigin], missing)
                    , ([dataDirectory file, publicOrigin], missing)
                    , ([dataDirectory empty, publicOrigin], incomplete)
                    , ([dataDirectory occupied, publicOrigin], incomplete)
                    , ([dataDirectory usable], "ESELSOHR_PUBLIC_ORIGIN is not set.\n")
                    , ([dataDirectory usable, ("ESELSOHR_PUBLIC_ORIGIN", "https://example.org/")], "ESELSOHR_PUBLIC_ORIGIN must be a lowercase origin such as https://example.org, without a trailing slash, path, query, fragment, or user information.\n")
                    , ([dataDirectory usable, ("ESELSOHR_PUBLIC_ORIGIN", "https://ab--cd.example")], "ESELSOHR_PUBLIC_ORIGIN must have a host that IDNA 2008 allows, so its name contains neither emoji, for example, nor a part such as ab--cd.\n")
                    , ([dataDirectory usable, publicOrigin, ("ESELSOHR_LISTEN", "127.0.0.1")], "ESELSOHR_LISTEN must be host:port, such as 127.0.0.1:6979 or [::1]:6979, the absolute path of a Unix socket with at most 103 visible ASCII characters, or systemd for a socket that systemd passes.\n")
                    , ([dataDirectory usable, publicOrigin, quota "0"], "ESELSOHR_COLLECTION_QUOTA must be a positive whole number of articles such as 5000, without a sign, leading zeros, or separators.\n")
                    ]
            forM_ rows $ \(environment, message) -> forM_ collectionCommands $ run environment >=> (@?= Finished (ExitFailure 1) "" message)
            contents directory >>= (@?= before)
        , testCase "variables without the prefix have no influence" . withData $ \directory -> do
            let others = [("ESELSOHR", "1"), ("OTHER_ESELSOHR_LISTEN", "1"), ("eselsohr_listen", "1")]
            finished <- run (dataDirectory directory : publicOrigin : others) ["create-collection"]
            (finishedStatus finished, finishedErrors finished) @?= (ExitSuccess, "")
        , testCase "a closed output stream stops every command" . withData $ \directory -> do
            let withoutInput process = process{std_in = NoStream}
                withoutOutput process = process{std_out = NoStream}
                withoutErrors process = process{std_err = NoStream}
            forM_ (["--version"] : [] : collectionCommands) $ \command -> do
                let stops change message =
                        runAs change [dataDirectory directory, publicOrigin] command >>= (@?= Finished (ExitFailure 1) "" message)
                stops withoutOutput "Standard output is not open for writing, so nothing was done.\n"
                mapM_ (`stops` "") [withoutErrors, withoutOutput . withoutErrors, withoutInput . withoutOutput . withoutErrors]
            listDirectory (directory </> "collections") >>= (@?= [])
        ]
  where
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
        , testCase "the locale doesn’t change the paths, which can have any bytes" . withData $ \directory ->
            -- The executable gets no variable for the locale, so its encoding would be ASCII.
            -- GHC writes the second name as the byte FF, which isn’t UTF-8 and which macOS doesn’t accept.
            forM_ ("f\252r sp\228ter" : ["\xDCFF" | os /= "darwin"]) $ \name -> do
                let other = directory </> name
                    backups = other </> "backups"
                forM_ [other </> "collections", backups] (createDirectoryIfMissing True)
                owner <- createOwner other
                runAs withBackups [dataDirectory other, publicOrigin] ["backup-all"] >>= (@?= Finished ExitSuccess "" "")
                runAs withBackups [dataDirectory other, publicOrigin] ["cleanup", "--backups"] >>= (@?= Finished ExitSuccess "There are no files of deleted collections.\n" "")
                listDirectory (other </> "collections") >>= (@?= sort ["lock", collectionFile owner]) . sort
                listDirectory backups >>= (@?= 1) . length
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
                    let message = "The owner link could not be printed. Reset the owner of collection " <> identifier <> " to get another link.\n"
                    (name, finished) @?= (name, Finished (ExitFailure 1) "" (encodeUtf8 message))
                _ -> assertFailure (name <> " left " <> show files)
        ]
  where
    -- The shell adds the last argument, because @process@ leaves out the bytes of an argument that aren’t UTF-8.
    withBackups command = case cmdspec command of
        RawCommand path arguments -> command{cmdspec = RawCommand "/bin/sh" (["-c", "exec \"$0\" \"$@\" \"$ESELSOHR_DATA_DIR/backups\"", path] <> arguments)}
        ShellCommand _ -> command
    secret = Text.takeWhileEnd (/= '.') . renderBearer

-- | macOS has no device that behaves like a full disk.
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
                    (exchangeStatus added, header "Location" added) @?= (303, [ownerPage owner <> "?added"])
                exchange port (request "GET" (ownerPage owner) [] "")
            after <- getCurrentTime

            exchangeStatus page @?= 200
            forM_ ["first", "second"] $ \name ->
                assertBool (Char8.unpack name <> " is missing") (("href=\"https://example.com/" <> name <> "\"") `ByteString.isInfixOf` exchangeBody page)
            finished @?= ("", "")
            stored <- SQL.withConnection (storedPath directory owner) $ \connection ->
                SQL.query_ connection "SELECT created_at FROM article ORDER BY url"
            let times = [before] <> map (fromTimestamp . SQL.fromOnly) stored <> [after]
            assertBool (show times) (length times == 4 && and (zipWith (<) times (drop 1 times)))
        , testCase "the server adds articles up to the configured quota" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            (statuses, _) <- serving [quota "2"] directory port $ mapM (fmap exchangeStatus . add port owner) ["first", "second", "third"]
            statuses @?= [303, 303, 409]
        , testCase "an article gets its URL as a title if no other one is found" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            (page, reported) <- serving [] directory port $ do
                added <- post port (ownerPage owner <> "/add") "url=http%3A%2F%2F127.0.0.1%2Fpage&title="
                (exchangeStatus added, header "Location" added) @?= (303, [ownerPage owner <> "?added"])
                exchange port (request "GET" (ownerPage owner) [] "")
            assertBool (Char8.unpack (exchangeBody page)) (">http://127.0.0.1/page</a>" `ByteString.isInfixOf` exchangeBody page)
            reported @?= ("", "")
        , testCase "without certificates, the server reports this and requires a title" . withData $ \directory -> do
            removeFile (snd (authority directory))
            owner <- createOwner directory
            port <- freePort
            let report = "No certificates of trusted authorities were found, so no titles are fetched, and every new article needs one. Install them, or name their file in SSL_CERT_FILE, and start Eselsohr again. If SSL_CERT_FILE or SSL_CERT_DIR is set, the server reads only what it names."
            (statuses, _) <- servingAfter [report] stop [] directory port $ do
                untitled <- post port (ownerPage owner <> "/add") "url=http%3A%2F%2F127.0.0.1%2Fpage&title="
                titled <- add port owner "first"
                pure (map exchangeStatus [untitled, titled])
            statuses @?= [422, 303]
        , testCase "the server answers through a Unix socket, whose user and group alone can connect, also after a crash" . withData $ \directory -> do
            owner <- createOwner directory
            let path = directory </> "socket"
                crash process = getFileStatus path >>= (@?= 0o660) . intersectFileModes accessModes . fileMode >> kill process
            forM_ [crash, stop] $ \end -> do
                (page, finished) <- servingAt path [] end [] directory (exchangeThrough path (request "GET" (ownerPage owner) [] ""))
                exchangeStatus page @?= 200
                assertBool (Char8.unpack (exchangeBody page)) ("Title (optional)" `ByteString.isInfixOf` exchangeBody page)
                finished @?= ("", "")
        , testCase "a collections directory that was removed or replaced is a fault that the operator learns about" . withData $ \directory -> do
            owner <- createOwner directory
            collection <- either (assertFailure . show) pure (parseCollectionId (Text.pack someCollection))
            stranger <- either (assertFailure . show) pure (newBearer collection (ByteString.replicate 32 1))
            port <- freePort
            let collections = directory </> "collections"
                elsewhere = directory </> "elsewhere"
                statusOfBoth = mapM (fmap exchangeStatus . visit port) [owner, stranger]
            (statuses, reported) <- serving [] directory port $ do
                before <- statusOfBoth
                renameDirectory collections elsewhere
                removed <- statusOfBoth
                createDirectory collections
                replaced <- statusOfBoth
                removeDirectory collections
                renameDirectory elsewhere collections
                after <- statusOfBoth
                pure [before, removed, replaced, after]
            statuses @?= [[200, 404], [500, 500], [500, 500], [200, 404]]
            let unavailable bearer = "Collection " <> Char8.pack (identifierOf bearer) <> " is unavailable."
            reported @?= ("", Char8.unlines (map unavailable [owner, stranger, owner, stranger]))
        , testCase "a connection beyond the limit waits until another one ends" . withData $ \directory -> do
            port <- freePort
            (_, written) <- serving [] directory port $ do
                -- Each of them has to give its place back.
                replicateM_ places (exchangeMaybe port "malformed\r\n\r\n")
                bracket (replicateM places (connecting port)) (mapM_ close) $ \idle -> do
                    answered <- newEmptyMVar
                    _ <- forkFinally (exchange port (request "GET" "/" [] "")) (putMVar answered)
                    early <- timeout 300000 (readMVar answered)
                    assertBool "the server took too many connections" (null early)
                    mapM_ close (take 1 idle)
                    takeMVar answered >>= either throwIO ((@?= 404) . exchangeStatus)
            written @?= ("", "")
        , testCase "a second server leaves the socket to the first one" . withData $ \directory -> do
            owner <- createOwner directory
            let path = directory </> "socket"
            (page, reported) <- servingAt path [] stop [] directory $ do
                finished <- run [dataDirectory directory, publicOrigin, listener path, authority directory] ["serve"]
                finished @?= Finished (ExitFailure 1) "" (occupied path "another process listens there")
                exchangeThrough path (request "GET" (ownerPage owner) [] "")
            (exchangeStatus page, reported) @?= (200, ("", ""))
        , testCase "a file in the place of the socket stops the server and stays" . withData $ \directory -> do
            let path = directory </> "socket"
            writeFile path "contents"
            finished <- run [dataDirectory directory, publicOrigin, listener path, authority directory] ["serve"]
            finished @?= Finished (ExitFailure 1) "" (occupied path "the file there is not a socket")
            readFile path >>= (@?= "contents")
        , testCase "a socket in a missing directory stops the server, which names its path" . withData $ \directory -> do
            -- The temporary directories of macOS leave only a few characters for a path.
            let path = directory </> "no" </> "socket"
            finished <- run [dataDirectory directory, publicOrigin, listener path, authority directory] ["serve"]
            finished @?= Finished (ExitFailure 1) "" ("The server stopped: " <> Char8.pack path <> ": Network.Socket.bind: does not exist (No such file or directory)\n")
        , testCase "an occupied address stops the server" . withData $ \directory ->
            bracket openFreePort (close . snd) $ \(port, _) -> do
                finished <- run [dataDirectory directory, publicOrigin, listener (loopback (fromIntegral port)), authority directory] ["serve"]
                finishedStatus finished @?= ExitFailure 1
                finishedOutput finished @?= ""
                assertBool (show finished) ("The server stopped: " `ByteString.isPrefixOf` finishedErrors finished)
        , testCase "the server answers through a Unix socket and a port that systemd passes" . withData $ \directory -> do
            owner <- createOwner directory
            let path = directory </> "socket"
                page = request "GET" (ownerPage owner) [] ""
                answers passed address use = do
                    listen passed 1
                    given <- withFdSocket passed (dup . Fd) >>= fdToHandle
                    command <- passingSocket "1" <$> executable (listener "systemd" : usable directory) ["serve"]
                    (answer, reported) <- servingWith command{std_in = UseHandle given} address [] stop $ do
                        -- Otherwise, the wait for a connection could stop the whole server.
                        withFdSocket passed ((`queryFdOption` NonBlockingRead) . Fd) >>= assertBool "the socket blocks"
                        use
                    (exchangeStatus answer, reported) @?= (200, ("", ""))
            bracket (socket AF_UNIX Stream defaultProtocol) close $ \passed -> do
                bind passed (SockAddrUnix path)
                answers passed path (exchangeThrough path page)
            bracket openFreePort (close . snd) $ \(port, passed) ->
                answers passed (loopback (fromIntegral port)) (exchange (fromIntegral port) page)
        , testCase "without exactly one socket for its process from systemd, the server stops" . withData $ \directory -> do
            let start change variables = runAs change (listener "systemd" : variables <> usable directory) ["serve"]
            finished <- sequence [start id [], start id [("LISTEN_PID", "1"), ("LISTEN_FDS", "1")], start (passingSocket "2") []]
            finished @?= replicate 3 (Finished (ExitFailure 1) "" "The server stopped: listen: does not exist (systemd has to pass exactly one socket)\n")
        ]
  where
    usable directory = [dataDirectory directory, publicOrigin, authority directory]
    occupied path reason = "The server stopped: " <> Char8.pack path <> ": listen: resource busy (" <> reason <> ")\n"

------------------------------------------------------------------------
-- Stopping the server
------------------------------------------------------------------------

stopTests :: TestTree
stopTests =
    testGroup
        "Stopping the server"
        [ testCase "a running request gets its response, and the next server opens its collection" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            forM_ [("first", sigTERM, sigINT), ("second", sigINT, sigTERM)] $ \(name, one, other) -> do
                let addition = additionOf name
                    end process = do
                        added <- exchangeLate port (ownerPage owner <> "/add") (ByteString.length addition) $ do
                            signal one process
                            awaitRefusal port
                            -- The later signals change nothing.
                            addition <$ mapM_ (`signal` process) [one, other]
                        fmap exchangeStatus added @?= Just 303
                        waitForProcess process >>= (@?= ExitSuccess)
                servingAfter [] end [] directory port (pure ()) >>= (@?= ((), ("", "")))
            (page, _) <- serving [] directory port $ exchange port (request "GET" (ownerPage owner) [] "")
            forM_ ["first", "second"] $ \name -> assertBool (Char8.unpack name <> " is missing") (name `ByteString.isInfixOf` exchangeBody page)
        , testCase "a request to a blocked collection gets the response of a busy one" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            let addition = additionOf "blocked"
                end process = do
                    added <- exchangeLate port (ownerPage owner <> "/add") (ByteString.length addition) (addition <$ signal sigTERM process)
                    fmap exchangeStatus added @?= Just 503
                    waitForProcess process >>= (@?= ExitSuccess)
            SQL.withConnection (storedPath directory owner) $ \connection -> do
                SQL.execute_ connection "BEGIN EXCLUSIVE"
                servingAfter [] end [] directory port (pure ()) >>= (@?= ((), ("", "")))
        , testCase "an idle connection doesn’t delay the end by more than two seconds" . withData $ \directory -> do
            port <- freePort
            let end process = bracket (connecting port) close . const $ do
                    -- The server accepts connections in their order, so it has accepted the idle one before it answers this request.
                    _ <- exchange port (request "GET" "/" [] "")
                    terminateProcess process
                    timeout 3000000 (waitForProcess process) >>= (@?= Just ExitSuccess)
            servingAfter [] end [] directory port (pure ()) >>= (@?= ((), ("", "")))
        , testCase "idle connections that take all places don’t either, while another one waits" . withData $ \directory -> do
            port <- freePort
            let end process = bracket (replicateM (places + 1) (connecting port)) (mapM_ close) . const $ do
                    -- Until then, the server has accepted as many of them as it can.
                    threadDelay 200000
                    terminateProcess process
                    timeout 3000000 (waitForProcess process) >>= (@?= Just ExitSuccess)
            servingAfter [] end [] directory port (pure ()) >>= (@?= ((), ("", "")))
        , testCase "a request that doesn’t end is cancelled, also if the server waits for a free descriptor" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            search <- getEnv "PATH"
            command <- executable [dataDirectory directory, publicOrigin, listener (loopback port), authority directory, ("PATH", search)] []
            others <- newEmptyMVar
            let addition = additionOf "unfinished"
                end process = do
                    added <- exchangeLate port (ownerPage owner <> "/add") (ByteString.length addition) $ do
                        replicateM 100 (connecting port) >>= putMVar others
                        -- Until then, the server has accepted as many of them as it can.
                        threadDelay 200000
                        ByteString.dropEnd 1 addition <$ terminateProcess process
                    added @?= Nothing
                    takeMVar others >>= mapM_ close
                    waitForProcess process >>= (@?= ExitSuccess)
            (_, (output, errors)) <- servingWith command{cmdspec = ShellCommand "ulimit -n 64 && exec eselsohr serve"} (loopback port) [] end (pure ())
            (output, nub (Char8.lines errors)) @?= ("", ["A request failed with an exception of type IOException."])
            stored <- SQL.withConnection (storedPath directory owner) (`SQL.query_` "SELECT count(*) FROM article")
            stored @?= [SQL.Only (0 :: Int)]
        , testCase "a server that waits for a reader of its messages ends too" . withData $ \directory -> do
            port <- freePort
            command <- executable [dataDirectory directory, publicOrigin, listener (loopback port), authority directory] ["serve"]
            bracket Posix.createPipe (closeFd . fst) $ \(readEnd, writeEnd) -> do
                -- The server would otherwise hold both ends of its messages.
                setFdOption readEnd CloseOnExec True
                fill writeEnd
                errors <- fdToHandle writeEnd
                withCreateProcess command{std_err = UseHandle errors} $ \_ _ _ process -> do
                    within "the server did not start in time" (awaitListener port)
                    within "the server did not end in time" (stop process)
        ]
  where
    -- Write to a pipe until it takes no more bytes.
    fill writeEnd = do
        setFdOption writeEnd NonBlockingRead True
        forM_ [4096, 1] $ \size -> tryJust (guard . isFullError) (forever (Posix.fdWrite writeEnd (replicate size '.')))
        setFdOption writeEnd NonBlockingRead False

    awaitListener port = do
        connected <- tryJust (guard . isDoesNotExistError) (connecting port >>= close)
        either (\() -> threadDelay 1000 >> awaitListener port) pure connected

    -- The server resets a connection that waits to be accepted at the stop.
    awaitRefusal port = do
        connected <- tryJust (\err -> guard (isDoesNotExistError err || isResourceVanishedError err)) (connecting port >>= close)
        forM_ connected $ \() -> threadDelay 1000 >> awaitRefusal port

-- | The number of connections that the server handles at once.
places :: Int
places = 200

connecting :: PortNumber -> IO Socket
connecting port = bracketOnError (socket AF_INET Stream defaultProtocol) close $ \client ->
    client <$ connect client (SockAddrInet port (tupleToHostAddress (127, 0, 0, 1)))

stop :: ProcessHandle -> IO ()
stop process = terminateProcess process >> waitForProcess process >>= (@?= ExitSuccess)

ownerPage :: Bearer -> ByteString
ownerPage owner = "/b/" <> encodeUtf8 (renderBearer owner)

add :: PortNumber -> Bearer -> ByteString -> IO Exchange
add port owner = post port (ownerPage owner <> "/add") . additionOf

additionOf :: ByteString -> ByteString
additionOf name = "url=https%3A%2F%2Fexample.com%2F" <> name <> "&title=" <> name

post :: PortNumber -> ByteString -> ByteString -> IO Exchange
post port target body = exchange port (request "POST" target ["Content-Length: " <> Char8.pack (show (ByteString.length body))] body)

-- | Start the server with these additional variables, use it, and return what it wrote to standard output and, after its start message, to standard error.
serving :: [(String, String)] -> FilePath -> PortNumber -> IO a -> IO (a, (ByteString, ByteString))
serving = servingAfter [] stop

-- | The same with lines that the server writes to standard error before its start message, and with another way to end it.
servingAfter :: [ByteString] -> (ProcessHandle -> IO ()) -> [(String, String)] -> FilePath -> PortNumber -> IO a -> IO (a, (ByteString, ByteString))
servingAfter reports end variables directory port = servingAt (loopback port) reports end variables directory

-- | The same with a listener as the server takes it and prints it.
servingAt :: String -> [ByteString] -> (ProcessHandle -> IO ()) -> [(String, String)] -> FilePath -> IO a -> IO (a, (ByteString, ByteString))
servingAt address reports end variables directory use = do
    command <- executable ([dataDirectory directory, publicOrigin, listener address, authority directory] <> variables) ["serve"]
    servingWith command address reports end use

servingWith :: CreateProcess -> String -> [ByteString] -> (ProcessHandle -> IO ()) -> IO a -> IO (a, (ByteString, ByteString))
servingWith command address reports end use =
    within "the server did not end in time" . withCreateProcess command $ \_ output errors process -> case (output, errors) of
        (Just output', Just errors') -> do
            forM_ (reports <> ["Eselsohr listens on " <> Char8.pack address <> " for https://example.org."]) $ \expected ->
                within "the server did not start in time" (Char8.hGetLine errors') >>= (@?= expected)
            result <- use
            end process
            _ <- waitForProcess process
            written <- (,) <$> ByteString.hGetContents output' <*> ByteString.hGetContents errors'
            pure (result, written)
        _ -> assertFailure "the server has no pipes"

-- | Let the process receive its standard input as systemd passes a socket, together with this number of sockets.
passingSocket :: String -> CreateProcess -> CreateProcess
passingSocket number command = case cmdspec command of
    RawCommand path arguments -> command{cmdspec = RawCommand "/bin/sh" (["-c", "export LISTEN_PID=$$ LISTEN_FDS=" <> number <> "; exec \"$0\" \"$@\" 3<&0 </dev/null", path] <> arguments)}
    ShellCommand _ -> command

-- | A port that was free a moment ago.
freePort :: IO PortNumber
freePort = do
    (port, reserved) <- openFreePort
    fromIntegral port <$ close reserved

------------------------------------------------------------------------
-- Backing up a collection
------------------------------------------------------------------------

backupTests :: TestTree
backupTests =
    testGroup
        "Backing up a collection"
        [ testCase "a backup beside additions contains every article from before, and no bearer" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            _ <- serving [] directory port . forM_ ["a", "b", "c"] $ \round' -> do
                forM_ ["1", "2"] $ \number -> add port owner (round' <> number) >>= (@?= 303) . exchangeStatus
                before <- titles (storedPath directory owner)
                bytes <- beside [add port owner (round' <> "-" <> Char8.pack (show number)) | number <- [1 :: Int ..]] (backUp directory owner)

                withSystemTempDirectory "eselsohr-backup" $ \other -> do
                    ByteString.writeFile (other </> "backup") bytes
                    copied <- titles (other </> "backup")
                    (round', filter (`notElem` copied) before) @?= (round', [])
                secret <- either (assertFailure . show) pure (Base64.decodeUnpadded (encodedSecret owner))
                assertBool "no hash" (bearerHash owner `ByteString.isInfixOf` bytes)
                assertBool "a secret" (not (any (`ByteString.isInfixOf` bytes) [secret, encodedSecret owner]))
            pure ()
        , testCase "the server works while nobody reads the output, which is then an error" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            _ <- serving [] directory port . waiting directory owner $ \output errors process -> do
                add port owner "new" >>= (@?= 303) . exchangeStatus
                page <- exchange port (request "GET" (ownerPage owner) [] "")
                exchangeStatus page @?= 200
                identifier <- SQL.withConnection (storedPath directory owner) (`SQL.query_` "SELECT lower(hex(id)) FROM article WHERE title = 'new'")
                deleted <- case identifier of
                    [SQL.Only digits] -> post port (ownerPage owner <> "/delete") ("article=" <> encodeUtf8 (hyphenated digits))
                    _ -> assertFailure "the article is missing"
                exchangeStatus deleted @?= 303

                getProcessExitCode process >>= (@?= Nothing)
                closeFd output
                waitForProcess process >>= (@?= ExitFailure 1)
                ByteString.hGetContents errors >>= (@?= incomplete)
            pure ()
        , testCase "a killed backup leaves no file behind" . withData $ \directory -> do
            owner <- createOwner directory
            waiting directory owner $ \output _ process -> do
                getProcessExitCode process >>= (@?= Nothing)
                kill process
                _ <- waitForProcess process
                listDirectory (directory </> "collections") >>= (@?= sort ["lock", collectionFile owner]) . sort
                closeFd output
        , testCase "an output that accepts nothing is an error" . withData $ \directory -> do
            owner <- createOwner directory
            forM_ brokenOutputs $ \(name, withOutput) -> do
                finished <- withOutput $ \output -> runAs (\command -> command{std_out = UseHandle output}) [dataDirectory directory, publicOrigin] ["backup", identifierOf owner]
                (name, finished) @?= (name, Finished (ExitFailure 1) "" incomplete)
        , testCase "a terminal is refused" . withData $ \directory -> do
            owner <- createOwner directory
            withTerminal $ \terminal -> do
                finished <- runAs (\command -> command{std_out = UseHandle terminal}) [dataDirectory directory, publicOrigin] ["backup", identifierOf owner]
                finished @?= Finished (ExitFailure 1) "" "A backup is not text. Redirect it to a file or a pipe.\n"
        , testCase "a malformed identifier is refused before anything else" $
            forM_ ["", "../" <> someCollection, someCollection <> ".sqlite", map toUpper someCollection] $ \identifier -> do
                finished <- mapM (run []) [["backup", identifier], ["export", identifier], ["reset-owner", identifier], ["restore", "--replace", identifier]]
                (identifier, nub finished) @?= (identifier, pure $ Finished (ExitFailure 1) "" "The collection has to be named by its identifier, which is the name of its file without .sqlite.\n")
        , testCase "a command that finds an empty file recommends a restore before the deletion" . withData $ \directory -> do
            owner <- createOwner directory
            writeFile (storedPath directory owner) ""
            forM_ [("backup", "No backup was written."), ("export", "Nothing was exported."), ("reset-owner", "The links were not changed.")] $ \(command, outcome) ->
                run [dataDirectory directory, publicOrigin] [command, identifierOf owner]
                    >>= (@?= Finished (ExitFailure 1) "" (outcome <> " The file of the collection is damaged or contains another collection. Restore a backup of this collection. If there is none and the file is empty, which an interrupted create-collection can cause, you can delete it.\n"))
        , testCase "a collection without a usable copy gives a message and no output" . withData $ \directory -> do
            let refuses identifier message = run [dataDirectory directory, publicOrigin] ["backup", identifier] >>= (@?= Finished (ExitFailure 1) "" ("No backup was written. " <> message <> "\n"))
            refuses someCollection "There is no collection with this identifier."
            forM_
                [ (["PRAGMA user_version = 2"], "This version of Eselsohr does not support the schema version of the collection.")
                , (["UPDATE collection_meta SET collection_id = x'123e4567e89b42d3a456426614174000'"], "The file of the collection is damaged or contains another collection. Restore a backup of this collection. If there is none and the file is empty, which an interrupted create-collection can cause, you can delete it.")
                , (["PRAGMA journal_mode = WAL"], "Another program has changed the collection to use a write-ahead log, which Eselsohr does not support.")
                , (["DROP INDEX article_tag_tag"], "The tables of the collection differ from those that this version of Eselsohr creates.")
                , (["DELETE FROM capability_permission", "DELETE FROM capability"], "The collection has no owner link, because its owner deleted it.")
                , (["INSERT INTO article_tag VALUES (zeroblob(16), 'haskell')"], "The collection is damaged.")
                ]
                $ \(changes, message) -> do
                    owner <- createOwner directory
                    SQL.withConnection (storedPath directory owner) $ \connection ->
                        forM_ changes $ \change -> SQL.query_ connection change :: IO [[SQL.SQLData]]
                    refuses (identifierOf owner) message
        ]
  where
    incomplete = "The backup could not be written completely. Delete what was written.\n"
    encodedSecret = encodeUtf8 . Text.takeWhileEnd (/= '.') . renderBearer
    hyphenated digits = Text.intercalate "-" [Text.take count (Text.drop start digits) | (start, count) <- [(0, 8), (8, 4), (12, 4), (16, 4), (20, 12)]]

    -- Send requests in another thread for as long as the action takes, which starts after the first success.
    beside requests action = do
        succeeded <- newEmptyMVar
        bracket (forkIO (forM_ requests (\send -> send >>= void . tryPutMVar succeeded . exchangeStatus))) killThread $ \_ -> do
            takeMVar succeeded >>= (@?= 303)
            action

titles :: FilePath -> IO [SQL.Only Text.Text]
titles file = SQL.withConnection file (`SQL.query_` "SELECT title FROM article")

backUp :: FilePath -> Bearer -> IO ByteString
backUp directory owner = do
    finished <- run [dataDirectory directory, publicOrigin] ["backup", identifierOf owner]
    (finishedStatus finished, finishedErrors finished) @?= (ExitSuccess, "")
    pure (finishedOutput finished)

{- | Start a backup that is a little larger than a pipe, wait until its output arrives, and leave it there.
With 17 pages, the command waits when it closes its output, because its last part is smaller than the buffer of a handle.
-}
waiting :: FilePath -> Bearer -> (Fd -> Handle -> ProcessHandle -> IO a) -> IO a
waiting directory owner use = do
    -- This URL doesn’t fit into the page of its index.
    SQL.withConnection (storedPath directory owner) $ \connection ->
        SQL.execute_ connection "INSERT INTO article (id, title, title_folded, url, state, created_at) VALUES (x'123e4567e89b42d3a456426614174002', 'long', 'long', printf('https://example.com/%01500d', 0), 'unread', 0)"
    command <- executable [dataDirectory directory, publicOrigin] ["backup", identifierOf owner]
    (readEnd, writeEnd) <- Posix.createPipe
    -- The command would otherwise hold both ends of its output.
    setFdOption readEnd CloseOnExec True
    output <- fdToHandle writeEnd
    within "the backup did not end in time" . withCreateProcess command{std_out = UseHandle output} $ \_ _ errors process -> case errors of
        Just errors' -> threadWaitRead readEnd >> use readEnd errors' process
        Nothing -> assertFailure "the backup has no pipe"

------------------------------------------------------------------------
-- Storing backups of all collections
------------------------------------------------------------------------

storedBackupTests :: TestTree
storedBackupTests =
    testGroup
        "Storing backups of all collections"
        [ testCase "backups beside a server contain its articles and the current time" . withBackups $ \directory -> do
            owners <- replicateM 2 (createOwner directory)
            port <- freePort
            before <- getCurrentTime
            _ <- serving [] directory port $ do
                forM_ owners $ \owner -> add port owner "stored" >>= (@?= 303) . exchangeStatus
                backUpAll directory [] >>= (@?= Finished ExitSuccess "" "")
            after <- getCurrentTime

            files <- listDirectory (backups directory)
            sort (map (backedUp . snd) (parsed files)) @?= sort (map bearerCollection owners)
            forM_ (parsed files) $ \(path, file) -> do
                titles (backups directory </> path) >>= (@?= [SQL.Only "stored"])
                assertBool path (addUTCTime (-1) before < begun file && begun file <= after)
        , testCase "backups are deleted after 30 days, or another number of days" . forM_ [([], [32, 31, 29], [31, 29]), ([], [32, 30.5, 29], [30.5, 29]), (["--days", "28"], [32, 31, 29], [29])] $ \(arguments, ages, left) -> withBackups $ \directory -> do
            owner <- createOwner directory
            time <- getCurrentTime
            let old number = nameOf (BackupFile (bearerCollection owner) (addUTCTime (negate (number * nominalDay)) time) Complete)
            forM_ ages $ \number -> writeFile (backups directory </> old number) ""
            backUpAll directory arguments >>= (@?= Finished ExitSuccess "" "")
            files <- listDirectory (backups directory)
            (length files, all ((`elem` files) . old) left) @?= (length left + 1, True)
        , testCase "a problem is an error that names the collection, and the others get a backup" . withBackups $ \directory -> do
            [damaged, interrupted, piped, intact, ahead, stuck, taken] <- replicateM 7 (createOwner directory)
            time <- getCurrentTime
            SQL.withConnection (storedPath directory damaged) $ \connection -> SQL.execute_ connection "PRAGMA user_version = 2"
            writeFile (storedPath directory interrupted <> "-journal") "unfinished"
            -- Nobody writes to this pipe, so the command must not wait for it.
            removeFile (storedPath directory piped)
            createNamedPipe (storedPath directory piped) ownerModes
            let file number owner = backups directory </> nameOf (BackupFile (bearerCollection owner) (addUTCTime (number * nominalDay) time) Complete)
                missing = backups directory </> someCollection <> ".2026-01-01T00-00-00Z.sqlite"
            mapM_ (`writeFile` "") [missing, file 1 ahead]
            createDirectory (file (-32) stuck)
            writeFile (file (-31) stuck) ""
            -- One of these names is that of the new backup.
            forM_ (map fromInteger [0 .. 60]) $ \second -> writeFile (file (second / 86400) taken) ""

            finished <- backUpAll directory []
            (finishedStatus finished, finishedOutput finished) @?= (ExitFailure 1, "")
            sort (Char8.lines (finishedErrors finished))
                @?= sort
                    [ "There is no new backup of collection " <> name damaged <> ". This version of Eselsohr does not support the schema version of the collection."
                    , "There is no new backup of collection " <> name interrupted <> ". A change of the collection was interrupted. To undo it, open the collection in the browser or back it up with the command backup."
                    , "There is no new backup of collection " <> name piped <> ". The file of the collection cannot be opened or read."
                    , "There are backups of collection " <> Char8.pack someCollection <> ", but it has no file. If its owner deleted it or you removed it, move or delete all files with its name in the directory for the backups. Otherwise, restore the newest one, which also brings back links that were revoked since then."
                    , "There is a backup of collection " <> name ahead <> " from the future, so no old one was deleted. If the clock is right now, move the backups with a wrong time to another directory."
                    , "The old backups of collection " <> name stuck <> " could not be deleted."
                    , "There is no new backup of collection " <> name taken <> ". It could not be written to the directory for the backups. If another backup of it began in the same second, run the command again."
                    ]
            files <- listDirectory (backups directory)
            sort (nub (map (backedUp . snd) (parsed files))) @?= sort (map bearerCollection [intact, ahead, stuck, taken] <> either (const []) pure (parseCollectionId (Text.pack someCollection)))

            run [dataDirectory directory, publicOrigin] ["backup", identifierOf interrupted] >>= (@?= ExitSuccess) . finishedStatus
            again <- backUpAll directory []
            filter (name interrupted `Char8.isInfixOf`) (Char8.lines (finishedErrors again)) @?= []
        , testCase "the command in the message corrects a deletion with a wrong time" . withBackups $ \directory -> do
            owner <- createOwner directory
            time <- getCurrentTime
            let file = storedPath directory owner
                old = nameOf (BackupFile (bearerCollection owner) (addUTCTime (-(31 * nominalDay)) time) Complete)
            SQL.withConnection file $ \connection ->
                mapM_ (SQL.execute_ connection) ["DELETE FROM capability_permission", "DELETE FROM capability", "DELETE FROM article"]
            writeFile (backups directory </> old) ""
            forM_ [-32, 1] $ \number -> do
                setModificationTime file (addUTCTime (number * nominalDay) time)
                backUpAll directory []
                    >>= (@?= Finished (ExitFailure 1) "" ("Collection " <> name owner <> " seems to have been deleted in the future or before its last backup, so no old one was deleted. If the clock is right now, set the time of the deletion to the present by running this in the data directory: touch -h collections/" <> name owner <> ".sqlite\n"))
                readCreateProcess (proc "touch" ["-h", "collections" </> collectionFile owner]){cwd = Just directory} "" >>= (@?= "")
                backUpAll directory [] >>= (@?= Finished ExitSuccess "" "")
                listDirectory (backups directory) >>= (@?= [old])
        , testCase "a backup waits for the end of a write, and leaves it out" . withBackups $ \directory -> do
            owner <- createOwner directory
            SQL.withConnection (storedPath directory owner) $ \connection -> do
                changing connection
                finished <- releasedLate (SQL.execute_ connection "ROLLBACK") (backUpAll directory [])
                finished @?= Finished ExitSuccess "" ""
            stored <- listDirectory (backups directory)
            mapM (fmap nub . titles . (backups directory </>)) stored >>= (@?= [[SQL.Only "stored"]])
        , testCase "while a collection is locked for a backup, nobody reads an interrupted write" . withData $ \directory -> do
            owner <- createOwner directory
            let path = storedPath directory owner
            SQL.withConnection path $ \connection -> do
                changing connection
                forM_ ["", "-journal"] $ \suffix -> copyFile (path <> suffix) (directory </> "interrupted" <> suffix)
            forM_ ["", "-journal"] $ \suffix -> renameFile (directory </> "interrupted" <> suffix) (path <> suffix)
            ByteString.readFile path >>= assertBool "the write changed nothing yet" . ByteString.isInfixOf "changed"

            reader <- openFd path Posix.ReadOnly defaultFileFlags
            lockShared reader >>= (@?= Right ())
            backup <- releasedLate (closeFd reader) (backUp directory owner)
            ByteString.writeFile (directory </> "backup") backup
            titles (directory </> "backup") >>= (@?= [SQL.Only "stored"]) . nub
        , testCase "a directory that can’t hold the backups, and another number of days than a positive one" . withBackups $ \directory -> do
            owner <- createOwner directory
            setFileMode (backups directory) (ownerReadMode `unionFileModes` ownerExecuteMode)
            -- Root can write to it anyway.
            user <- getEffectiveUserID
            backUpAll directory []
                >>= ( @?=
                        if user == 0
                            then Finished ExitSuccess "" ""
                            else Finished (ExitFailure 1) "" ("There is no new backup of collection " <> name owner <> ". It could not be copied. The command needs write access to the directory for the backups, space for two copies there, and enough memory for another one.\n")
                    )
            let refuses arguments message = run [dataDirectory directory, publicOrigin] ("backup-all" : arguments) >>= (@?= Finished (ExitFailure 1) "" (message <> "\n"))
            forM_ ["missing", "lock"] $ \name' ->
                refuses [directory </> "collections" </> name'] "Nothing was backed up, because the directory for the backups or the one of the collections cannot be read."
            forM_ ["0", "-1", "030", "1.5", "", "many"] $ \number ->
                refuses ["--days", number, backups directory] "The number of days has to be a positive whole number, such as 30."
        ]
  where
    backups directory = directory </> "backups"
    withBackups use = withData $ \directory -> createDirectory (backups directory) >> use directory
    backUpAll directory arguments = run [dataDirectory directory, publicOrigin] ("backup-all" : arguments <> [backups directory])
    parsed files = [(name', file) | name' <- files, Just file <- [parseBackupFileName (osPath name')]]
    name = encodeUtf8 . renderCollectionId . bearerCollection

    -- With so little memory, SQLite writes changed pages to the file before the commit.
    changing connection =
        mapM_
            (SQL.execute_ connection)
            [ "WITH RECURSIVE numbered(n) AS (VALUES (1) UNION ALL SELECT n + 1 FROM numbered WHERE n < 200) INSERT INTO article (id, title, title_folded, url, state, created_at) SELECT randomblob(16), 'stored', 'stored', printf('https://example.com/%0*d', 300, n), 'unread', n FROM numbered"
            , "PRAGMA cache_size = 1"
            , "BEGIN IMMEDIATE"
            , "UPDATE article SET title = 'changed'"
            ]

------------------------------------------------------------------------
-- Exporting the articles
------------------------------------------------------------------------

exportTests :: TestTree
exportTests =
    testGroup
        "Exporting the articles"
        [ testCase "an export beside a running server contains the articles and nothing else" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            exportOf directory owner >>= (@?= Finished ExitSuccess (document []) "")
            (exported, _) <- serving [] directory port $ do
                forM_ ["first", "%C3%BCber"] $ add port owner >=> (@?= 303) . exchangeStatus
                exportOf directory owner

            times <- SQL.withConnection (storedPath directory owner) (`SQL.query_` "SELECT created_at / 1000000 FROM article ORDER BY created_at DESC") :: IO [SQL.Only Int]
            let bookmark (name, title) (SQL.Only seconds) = "<DT><A HREF=\"https://example.com/" <> name <> "\" ADD_DATE=\"" <> Char8.pack (show seconds) <> "\" TOREAD=\"1\">" <> title <> "</A>"
                bookmarks = zipWith bookmark [("%C3%BCber", encodeUtf8 "\252ber"), ("first", "first")] times
            exported @?= Finished ExitSuccess (document (["<DT><H3>Unread</H3>", "<DL><p>"] <> bookmarks <> ["</DL><p>"])) ""
        , testCase "an export waits longer than a request for a blocked collection" . withData $ \directory -> do
            owner <- createOwner directory
            SQL.withConnection (storedPath directory owner) $ \connection -> do
                SQL.execute_ connection "BEGIN EXCLUSIVE"
                exported <- releasedLate (SQL.execute_ connection "ROLLBACK") (exportOf directory owner)
                exported @?= Finished ExitSuccess (document []) ""
        , testCase "an output that accepts nothing is an error" . withData $ \directory -> do
            owner <- createOwner directory
            forM_ brokenOutputs $ \(name, withOutput) -> do
                finished <- withOutput $ \output -> runAs (\command -> command{std_out = UseHandle output}) [dataDirectory directory, publicOrigin] ["export", identifierOf owner]
                (name, finished) @?= (name, Finished (ExitFailure 1) "" "The articles could not be written completely. Delete what was written.\n")
        , testCase "a collection without a usable copy or with a malformed article gives a message and no output" . withData $ \directory -> do
            let refuses identifier message = run [dataDirectory directory, publicOrigin] ["export", identifier] >>= (@?= Finished (ExitFailure 1) "" ("Nothing was exported. " <> message <> "\n"))
            refuses someCollection "There is no collection with this identifier."
            owner <- createOwner directory
            SQL.withConnection (storedPath directory owner) $ \connection -> do
                SQL.execute_ connection "INSERT INTO article (id, title, title_folded, url, state, created_at) VALUES (zeroblob(16), 'title', 'title', 'https://example.com/', 'unread', 0)"
                refuses (identifierOf owner) "The collection is damaged."
                mapM_ (SQL.execute_ connection) ["DELETE FROM article", "DELETE FROM capability_permission", "DELETE FROM capability"]
            refuses (identifierOf owner) "The collection has no owner link, because its owner deleted it."
        ]
  where
    exportOf directory owner = run [dataDirectory directory, publicOrigin] ["export", identifierOf owner]
    document entries =
        Char8.unlines $
            ["<!DOCTYPE NETSCAPE-Bookmark-file-1>", "<META HTTP-EQUIV=\"Content-Type\" CONTENT=\"text/html; charset=UTF-8\">", "<TITLE>Bookmarks</TITLE>", "<H1>Bookmarks</H1>", "<DL><p>"]
                <> entries
                <> ["</DL><p>"]

------------------------------------------------------------------------
-- Resetting the owner
------------------------------------------------------------------------

resetTests :: TestTree
resetTests =
    testGroup
        "Resetting the owner"
        [ testCase "a running server accepts only the new link afterward, which shows the articles" . withData $ \directory -> do
            owner <- createOwner directory
            neighbor <- createOwner directory
            child <- either (assertFailure . show) pure (newBearer (bearerCollection owner) (ByteString.replicate 32 1))
            SQL.withConnection (storedPath directory owner) $ \connection -> do
                SQL.execute connection "INSERT INTO capability SELECT x'123e4567e89b42d3a456426614174001', ?, id, NULL, 4000000000000000, 1, 'Shared', NULL, NULL FROM capability WHERE parent_id IS NULL" (SQL.Only (bearerHash child))
                SQL.execute_ connection "INSERT INTO capability_permission VALUES (x'123e4567e89b42d3a456426614174001', 'read')"

            port <- freePort
            ((before, renewed, after), reported) <- serving [] directory port $ do
                add port owner "kept" >>= (@?= 303) . exchangeStatus
                let statuses = mapM (fmap exchangeStatus . visit port) [owner, child, neighbor]
                before <- statuses
                renewed <- resetOwner directory owner
                after <- statuses
                page <- visit port renewed
                (exchangeStatus page, "https://example.com/kept" `ByteString.isInfixOf` exchangeBody page) @?= (200, True)
                pure (before, renewed, after)
            before @?= [200, 200, 200]
            after @?= [404, 404, 200]
            reported @?= ("", "")
            again <- resetOwner directory owner
            length (nub (map renderBearer [owner, renewed, again])) @?= 3
        , testCase "a reset waits longer than a request for a blocked collection" . withData $ \directory -> do
            owner <- createOwner directory
            SQL.withConnection (storedPath directory owner) $ \connection -> do
                SQL.execute_ connection "BEGIN IMMEDIATE"
                void $ releasedLate (SQL.execute_ connection "ROLLBACK") (resetOwner directory owner)
        , testCase "an output that accepts nothing is an error, after which the previous links have ended" . withData $ \directory ->
            forM_ brokenOutputs $ \(name, withOutput) -> do
                owner <- createOwner directory
                port <- freePort
                finished <- withOutput $ \output -> runAs (\command -> command{std_out = UseHandle output}) [dataDirectory directory, publicOrigin] ["reset-owner", identifierOf owner]
                let message = "The new owner link could not be printed, and all previous links to collection " <> Char8.pack (identifierOf owner) <> " have ended. Run the command again to get another link.\n"
                (name, finished) @?= (name, Finished (ExitFailure 1) "" message)
                renewed <- resetOwner directory owner
                (statuses, _) <- serving [] directory port (mapM (fmap exchangeStatus . visit port) [owner, renewed])
                (name, statuses) @?= (name, [404, 200])
        , testCase "an error at the end of the commit says that the previous links may have ended" . withData $ \directory -> do
            owner <- createOwner directory
            let file = storedPath directory owner
                journal = file <> "-journal"
            command <- executable [dataDirectory directory, publicOrigin] ["reset-owner", identifierOf owner]
            finished <- SQL.withConnection file $ \connection -> do
                -- The commit waits for this read, and SQLite can’t remove the journal afterward.
                SQL.execute_ connection "BEGIN DEFERRED"
                _ <- SQL.query_ connection "SELECT count(*) FROM article" :: IO [SQL.Only Int]
                within "the reset did not end in time" . withCreateProcess command $ \_ output errors process -> do
                    let awaitJournal = doesFileExist journal >>= \exists -> unless exists (threadDelay 1000 >> awaitJournal)
                    awaitJournal
                    removeFile journal
                    SQL.execute_ connection "ROLLBACK"
                    status <- waitForProcess process
                    Finished status <$> maybe (pure "") ByteString.hGetContents output <*> maybe (pure "") ByteString.hGetContents errors
            finished @?= Finished (ExitFailure 1) "" "Storing the new owner link ended with an error, and all previous links to the collection may have ended. Run the command again to get a new one.\n"
            void (resetOwner directory owner)
        , testCase "a collection that can’t be reset gives a message and stays as it is" . withData $ \directory -> do
            let refuses identifier message = run [dataDirectory directory, publicOrigin] ["reset-owner", identifier] >>= (@?= Finished (ExitFailure 1) "" ("The links were not changed. " <> message <> "\n"))
            refuses someCollection "There is no collection with this identifier."
            forM_
                [ (["PRAGMA user_version = 2"], "This version of Eselsohr does not support the schema version of the collection.")
                , (["UPDATE collection_meta SET collection_id = x'123e4567e89b42d3a456426614174000'"], "The file of the collection is damaged or contains another collection. Restore a backup of this collection. If there is none and the file is empty, which an interrupted create-collection can cause, you can delete it.")
                , (["PRAGMA journal_mode = WAL"], "The new owner link could not be stored, because the command lacks space or write access, or because the collection is damaged.")
                , (["DELETE FROM capability_permission", "DELETE FROM capability"], "The collection has no owner link, because its owner deleted it or because it is damaged.")
                ]
                $ \(changes, message) -> do
                    owner <- createOwner directory
                    let file = storedPath directory owner
                    SQL.withConnection file $ \connection ->
                        forM_ changes $ \change -> SQL.query_ connection change :: IO [[SQL.SQLData]]
                    before <- ByteString.readFile file
                    refuses (identifierOf owner) message
                    ByteString.readFile file >>= (@?= before)
        ]

resetOwner :: FilePath -> Bearer -> IO Bearer
resetOwner directory owner = do
    finished <- run [dataDirectory directory, publicOrigin] ["reset-owner", identifierOf owner]
    (finishedStatus finished, finishedErrors finished) @?= (ExitSuccess, "")
    (introduction, bearer) <- printedOwner finished
    introduction @?= "All previous links to collection " <> Char8.pack (identifierOf owner) <> " have ended. Its new owner link grants full access to it and cannot be shown again:"
    identifierOf bearer @?= identifierOf owner
    pure bearer

visit :: PortNumber -> Bearer -> IO Exchange
visit port bearer = exchange port (request "GET" (ownerPage bearer) [] "")

------------------------------------------------------------------------
-- Restoring a collection
------------------------------------------------------------------------

restoreTests :: TestTree
restoreTests =
    testGroup
        "Restoring a collection"
        [ testCase "a backup replaces its collection once the server has ended and only on request" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            let collection = Char8.pack (identifierOf owner)
                stored = ByteString.readFile (storedPath directory owner)
            (backup, _) <- serving [] directory port $ do
                add port owner "kept" >>= (@?= 303) . exchangeStatus
                backup <- backUp directory owner
                add port owner "newer" >>= (@?= 303) . exchangeStatus

                served <- stored
                restore directory ["--replace", identifierOf owner] backup
                    >>= (@?= Finished (ExitFailure 1) "" "Eselsohr or one of its commands is using the collections. Stop it and try again.\n")
                stored >>= (@?= served)
                pure backup

            before <- stored
            restore directory [] backup
                >>= (@?= refused ("There is already a collection " <> collection <> ". To replace it and lose its changes since the backup, add --replace " <> collection <> "."))
            restore directory ["--replace", someCollection] backup >>= (@?= refused ("The backup contains another collection, " <> collection <> "."))
            stored >>= (@?= before)

            restore directory ["--replace", identifierOf owner] backup >>= (@?= Finished ExitSuccess ("Restored collection " <> collection <> ".\n") "")
            shown directory port owner >>= (@?= (200, [True, False]))
        , testCase "a backup creates its collection in another data directory, where its links work" . withData $ \directory -> withData $ \other -> do
            owner <- createOwner directory
            port <- freePort
            _ <- serving [] directory port (add port owner "kept")
            backup <- backUp directory owner

            finished <- restore other [] backup
            finishedStatus finished @?= ExitSuccess
            listDirectory (other </> "collections") >>= (@?= sort ["lock", collectionFile owner]) . sort
            shown other port owner >>= (@?= (200, [True, False]))
        , testCase "a one-time link that was opened after the backup is unopened again, and its new address stops working" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            let opening digit sent = post port (sent <> "/open") ("opening=" <> Char8.replicate 64 digit)
                statuses = mapM (\address -> exchangeStatus <$> exchange port (request "GET" address [] ""))
            ((backup, sent, opened), _) <- serving [] directory port $ do
                created <- post port (ownerPage owner <> "/link") "scope=collection&days=7&permission=read&one-time=yes"
                let sent = newLink created
                backup <- backUp directory owner
                [opened] <- map (Char8.takeWhile (/= '?')) . header "Location" <$> opening 'a' sent
                statuses [sent, opened] >>= (@?= [404, 200])
                pure (backup, sent, opened)

            restore directory ["--replace", identifierOf owner] backup >>= (@?= ExitSuccess) . finishedStatus
            void . serving [] directory port $ do
                statuses [sent, opened] >>= (@?= [200, 404])
                list <- exchange port (request "GET" (ownerPage owner <> "/links") [] "")
                assertBool "the link isn’t listed as unopened" ("Nobody has opened the link yet." `ByteString.isInfixOf` exchangeBody list)
                opening 'b' sent >>= (@?= 303) . exchangeStatus
                statuses [sent, opened] >>= (@?= [404, 404])
        , testCase "a link with limited additions gets back those that it has used since the backup" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            let submitAll link = mapM (\number -> exchangeStatus <$> post port (link <> "/add") ("title=Title&url=https://example.com/" <> number)) ["1", "2"]
            ((backup, link), _) <- serving [] directory port $ do
                link <- newLink <$> post port (ownerPage owner <> "/link") "scope=collection&days=7&permission=add&additions=1"
                backup <- backUp directory owner
                submitAll link >>= (@?= [303, 409])
                pure (backup, link)

            restore directory ["--replace", identifierOf owner] backup >>= (@?= ExitSuccess) . finishedStatus
            void . serving [] directory port $ submitAll link >>= (@?= [303, 409])
        , testCase "a restore that is killed while it reads changes nothing, and the next one succeeds" . withData $ \directory -> do
            owner <- createOwner directory
            backup <- backUp directory owner
            let stored = ByteString.readFile (storedPath directory owner)
                copy = directory </> "collections" </> "restore.tmp"
            SQL.withConnection (storedPath directory owner) (`SQL.execute_` "UPDATE capability SET petname = 'Owner'")
            before <- stored

            command <- executable [dataDirectory directory, publicOrigin] ["restore", "--replace", identifierOf owner]
            within "the restore did not start in time" . withCreateProcess command $ \input _ _ process -> do
                forM_ input $ \pipe -> ByteString.hPut pipe (ByteString.dropEnd 1 backup) >> hFlush pipe
                let awaitCopy = doesFileExist copy >>= \exists -> unless exists (threadDelay 1000 >> awaitCopy)
                awaitCopy
                getProcessExitCode process >>= (@?= Nothing)
                kill process
                waitForProcess process >>= (@?= ExitFailure (-9))
            stored >>= (@?= before)

            restore directory ["--replace", identifierOf owner] backup >>= (@?= ExitSuccess) . finishedStatus
            stored >>= (@?= backup)
            listDirectory (directory </> "collections") >>= (@?= sort ["lock", collectionFile owner]) . sort
        , testCase "a restore succeeds even if its message can’t be printed" . forM_ brokenOutputs $ \(name, withOutput) -> withData $ \directory -> do
            owner <- createOwner directory
            backup <- backUp directory owner
            let stored = storedPath directory owner
            SQL.withConnection stored (`SQL.execute_` "UPDATE capability SET petname = 'Owner'")
            finished <- withOutput $ \output -> restoreAs (\command -> command{std_out = UseHandle output}) directory ["--replace", identifierOf owner] backup
            (name, finished) @?= (name, Finished ExitSuccess "" "")
            ByteString.readFile stored >>= (@?= backup)
        , testCase "an input that is no backup gives a message and creates nothing" . withData $ \directory -> withData $ \other -> do
            owner <- createOwner directory
            backup <- backUp directory owner
            let refuses message input = restore other [] input >>= (@?= refused message)
            refuses "The input is not a backup." ""
            refuses "The backup is incomplete or damaged." (ByteString.dropEnd 1 backup)
            forM_
                [ (["PRAGMA user_version = 2"], "This version of Eselsohr does not support the schema version of the backup.")
                , (["PRAGMA journal_mode = WAL"], "The input differs from the backups of this version of Eselsohr.")
                , (["DROP INDEX article_tag_tag"], "The input differs from the backups of this version of Eselsohr.")
                , (["DELETE FROM capability_permission", "DELETE FROM capability"], "The backup contains no owner link, so nobody could open the collection.")
                , (["INSERT INTO article_tag VALUES (zeroblob(16), 'haskell')"], "The backup is damaged.")
                ]
                $ \(changes, message) -> do
                    let changed = directory </> "changed"
                    ByteString.writeFile changed backup
                    SQL.withConnection changed $ \connection -> forM_ changes $ \change -> SQL.query_ connection change :: IO [[SQL.SQLData]]
                    ByteString.readFile changed >>= refuses message
            listDirectory (other </> "collections") >>= (@?= ["lock"])
        , testCase "a terminal and a closed input are refused" . withData $ \directory -> do
            let from input = runAs (\command -> command{std_in = input}) [dataDirectory directory, publicOrigin] ["restore"]
            withTerminal (from . UseHandle) >>= (@?= Finished (ExitFailure 1) "" "A backup is not text. Redirect it from a file or a pipe.\n")
            -- On macOS, the descriptor that takes the place of a closed input fails at once instead of looking unusual.
            closed <- from NoStream
            (finishedStatus closed, finishedOutput closed) @?= (ExitFailure 1, "")
            assertBool ("unexpected message: " <> show closed) $
                finishedErrors closed `elem` ["Standard input is closed, so nothing was done.\n", "Nothing was restored. The input could not be read to its end.\n"]
            listDirectory (directory </> "collections") >>= (@?= []) . filter (/= "lock")
        ]
  where
    refused message = Finished (ExitFailure 1) "" ("Nothing was restored. " <> message <> "\n")

    restore = restoreAs id
    restoreAs change directory arguments backup = withSystemTempDirectory "eselsohr-backup" $ \other -> do
        ByteString.writeFile (other </> "backup") backup
        input <- openFile (other </> "backup") ReadMode
        runAs (\command -> change command{std_in = UseHandle input}) [dataDirectory directory, publicOrigin] ("restore" : arguments)

    -- The path of the link that the response to a request for one shows.
    newLink = Char8.takeWhile (/= '"') . snd . ByteString.breakSubstring "/b/" . snd . ByteString.breakSubstring "https://example.org/b/" . exchangeBody

    shown directory port owner = do
        (page, _) <- serving [] directory port (exchange port (request "GET" (ownerPage owner) [] ""))
        pure (exchangeStatus page, [("https://example.com/" <> name) `ByteString.isInfixOf` exchangeBody page | name <- ["kept", "newer"]])

------------------------------------------------------------------------
-- Removing the files of deleted collections
------------------------------------------------------------------------

cleanupTests :: TestTree
cleanupTests =
    testGroup
        "Removing the files of deleted collections"
        [ testCase "a deleted collection keeps its file until the server and the last backup are gone" . withData $ \directory -> do
            [deleted, other] <- replicateM 2 (createOwner directory)
            let backups = directory </> "backups"
                backup = backups </> identifierOf deleted <> ".2026-01-01T00-00-00Z.sqlite"
                file = storedPath directory deleted
                message start end = Finished ExitSuccess (start <> " the file of the deleted collection " <> Char8.pack (identifierOf deleted) <> end <> "\n") ""
                backUpAll = run [dataDirectory directory, publicOrigin] ["backup-all", backups] >>= (@?= Finished ExitSuccess "" "")
            createDirectory backups
            writeFile backup ""

            port <- freePort
            _ <- serving [] directory port $ do
                post port (ownerPage deleted <> "/delete-collection") "confirm=yes" >>= (@?= 303) . exchangeStatus
                cleanUp directory [] >>= (@?= Finished (ExitFailure 1) "" "Eselsohr or one of its commands is using the collections. Stop it and try again.\n")
                mapM (fmap exchangeStatus . visit port) [deleted, other] >>= (@?= [404, 200])

            -- The backup is older than the deletion, which was 31 days ago.
            getCurrentTime >>= setModificationTime file . addUTCTime (-(31 * nominalDay))
            cleanUp directory ["--backups", backups] >>= (@?= message "Kept" ", because there are still backups of it. Run the command again once backup-all has deleted them.")
            backUpAll
            doesFileExist backup >>= (@?= False)
            cleanUp directory ["--backups", backups] >>= (@?= message "Removed" ".")
            listDirectory (directory </> "collections") >>= (@?= sort ["lock", collectionFile other]) . sort

            -- Two backups of the other collection can’t begin in the same second.
            threadDelay 1000000
            backUpAll
            cleanUp directory [] >>= (@?= Finished ExitSuccess "There are no files of deleted collections.\n" "")
            (statuses, _) <- serving [] directory port (mapM (fmap exchangeStatus . visit port) [deleted, other])
            statuses @?= [404, 200]
        , testCase "a problem is an error that names the collection, and the files of the others are removed" . withData $ \directory -> do
            owners@[empty, newer, stuck, _] <- replicateM 4 (createOwner directory)
            let path = storedPath directory
            mapM_ (deleteStored . path) owners
            writeFile (path empty) ""
            SQL.withConnection (path newer) (`SQL.execute_` "PRAGMA user_version = 2")
            createDirectory (path stuck <> "-shm")

            finished <- cleanUp directory []
            (finishedStatus finished, length (Char8.lines (finishedOutput finished))) @?= (ExitFailure 1, 1)
            sort (Char8.lines (finishedErrors finished))
                @?= sort
                    [ "There is a problem with collection " <> Char8.pack (identifierOf empty) <> ". Its file is not a database. Restore a backup of this collection. If there is none and the file is empty, which an interrupted create-collection can cause, you can delete it."
                    , "There is a problem with collection " <> Char8.pack (identifierOf newer) <> ". This version of Eselsohr does not support the schema version of the collection."
                    , notRemoved stuck
                    ]
            files <- listDirectory (directory </> "collections")
            sort files @?= sort (["lock", collectionFile stuck <> "-shm"] <> map collectionFile [empty, newer, stuck])
        , testCase "a missing directory of backups removes nothing" . withData $ \directory -> do
            owner <- createOwner directory
            deleteStored (storedPath directory owner)
            cleanUp directory ["--backups", directory </> "missing"]
                >>= (@?= Finished (ExitFailure 1) "" "Nothing was removed, because the directory with the backups cannot be read.\n")
            listDirectory (directory </> "collections") >>= (@?= sort ["lock", collectionFile owner]) . sort
        , testCase "files are removed and a problem is reported even if standard output can’t be written" . forM_ brokenOutputs $ \(name, withOutput) -> withData $ \directory -> do
            [deleted, stuck] <- replicateM 2 (createOwner directory)
            let path = storedPath directory
                cleansUp finished files = do
                    withOutput (\output -> cleanUpAs (\command -> command{std_out = UseHandle output}) directory []) >>= (@?= (name, finished)) . (name,)
                    listDirectory (directory </> "collections") >>= (@?= sort ("lock" : files)) . sort
            mapM_ (deleteStored . path) [deleted, stuck]
            createDirectory (path stuck <> "-shm")
            cleansUp (Finished (ExitFailure 1) "" (notRemoved stuck <> "\n")) [collectionFile stuck, collectionFile stuck <> "-shm"]
            removeDirectory (path stuck <> "-shm")
            cleansUp (Finished ExitSuccess "" "") []
        ]
  where
    cleanUp = cleanUpAs id
    cleanUpAs change directory arguments = runAs change [dataDirectory directory, publicOrigin] ("cleanup" : arguments)
    deleteStored path = SQL.withConnection path $ \connection ->
        mapM_ (SQL.execute_ connection) ["DELETE FROM capability_permission", "DELETE FROM capability"]
    notRemoved owner = "The file of the deleted collection " <> Char8.pack (identifierOf owner) <> " could not be removed."

-- | Supply the inner end of a new terminal.
withTerminal :: (Handle -> IO a) -> IO a
withTerminal use = bracket openPseudoTerminal (\(outer, inner) -> closeFd outer >> closeFd inner) $ \(_, inner) -> dup inner >>= fdToHandle >>= use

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
            bracket openFreePort (close . snd) $ \(port, _) -> forM_ collectionCommands $ \command -> do
                finished <- run [dataDirectory directory, publicOrigin, listener (loopback (fromIntegral port))] command
                finished @?= Finished (ExitFailure 1) "" (if command `elem` [["restore"], ["cleanup"]] then "Eselsohr or one of its commands is using the collections. Stop it and try again.\n" else "Another command of Eselsohr is replacing or removing collections. Try again when it has ended.\n")
            stored directory >>= (@?= before)
        , testCase "a server lets other commands share the lock until it is killed" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            _ <- servingAfter [] kill [] directory port $ do
                second <- createOwner directory
                another <- freePort
                (statuses, _) <- serving [] directory another $ mapM (fmap exchangeStatus . uncurry visit) [(port, second), (another, owner)]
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
            forM_ collectionCommands $
                run [dataDirectory directory, publicOrigin] >=> (@?= Finished (ExitFailure 1) "" "The file collections/lock in the data directory cannot be opened or locked.\n")
            listDirectory (directory </> "collections") >>= (@?= ["lock"])
        ]
  where
    -- While this process holds the lock, it can’t read the lock file.
    stored directory = do
        files <- filter (/= "lock") . sort <$> listDirectory (directory </> "collections")
        forM files $ \file -> (file,) <$> ByteString.readFile (directory </> "collections" </> file)

kill :: ProcessHandle -> IO ()
kill = signal sigKILL

signal :: Signal -> ProcessHandle -> IO ()
signal number process = getPid process >>= mapM_ (signalProcess number)

-- | Hold the lock alone in this process, which never releases it.
holdAlone :: FilePath -> IO (Either LockError ())
holdAlone directory = do
    collections <- mkCollectionDirectory (osPath (directory </> "collections")) >>= either (assertFailure . show) pure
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

run :: [(String, String)] -> [String] -> IO Finished
run = runAs id

-- | Run the executable with other streams, and return only what it writes to a pipe created here.
runAs :: (CreateProcess -> CreateProcess) -> [(String, String)] -> [String] -> IO Finished
runAs change environment arguments = do
    command <- change <$> executable environment arguments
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

within :: String -> IO a -> IO a
within message action = timeout limit action >>= maybe (assertFailure message) pure

-- | Ten seconds in microseconds.
limit :: Int
limit = 10000000

-- | Run a test with a data directory that contains an empty collections directory and the file of 'authority'.
withData :: (FilePath -> IO a) -> IO a
withData use = withSystemTempDirectory "eselsohr-executable" $ \directory -> do
    createDirectory (directory </> "collections")
    writeFile (snd (authority directory)) testAuthority
    use directory

createOwner :: FilePath -> IO Bearer
createOwner directory = do
    finished <- run [dataDirectory directory, publicOrigin] ["create-collection"]
    (finishedStatus finished, finishedErrors finished) @?= (ExitSuccess, "")
    (introduction, owner) <- printedOwner finished
    introduction @?= "Created collection " <> Char8.pack (identifierOf owner) <> ". Its owner link grants full access to it and cannot be shown again:"
    pure owner

printedOwner :: Finished -> IO (ByteString, Bearer)
printedOwner finished = case Char8.lines (finishedOutput finished) of
    [introduction, "", url]
        | Just bearer <- ByteString.stripPrefix "https://example.org/b/" url ->
            (introduction,) <$> either (assertFailure . show) pure (parseBearer (Text.pack (Char8.unpack bearer)))
    _ -> assertFailure (show finished)

identifierOf :: Bearer -> String
identifierOf = Text.unpack . renderCollectionId . bearerCollection

collectionFile :: Bearer -> FilePath
collectionFile owner = identifierOf owner <> ".sqlite"

storedPath :: FilePath -> Bearer -> FilePath
storedPath directory owner = directory </> "collections" </> collectionFile owner

-- | Run a command while something blocks it, which is released after more time than a request waits.
releasedLate :: IO () -> IO a -> IO a
releasedLate release = bracket (forkIO (threadDelay (ceiling (1.4 * waitSeconds requestWait * 1000000)) >> release)) killThread . const

-- | The arguments of every command that opens collections.
collectionCommands :: [[String]]
collectionCommands = [["serve"], ["create-collection"], ["backup", someCollection], ["backup-all", "."], ["export", someCollection], ["reset-owner", someCollection], ["restore"], ["cleanup"]]

nameOf :: BackupFile -> FilePath
nameOf = filePath . backupFileName

-- | An identifier that no test stores.
someCollection :: String
someCollection = "123e4567-e89b-42d3-a456-426614174000"

dataDirectory :: FilePath -> (String, String)
dataDirectory = ("ESELSOHR_DATA_DIR",)

publicOrigin :: (String, String)
publicOrigin = ("ESELSOHR_PUBLIC_ORIGIN", "https://example.org")

quota :: String -> (String, String)
quota = ("ESELSOHR_COLLECTION_QUOTA",)

listener :: String -> (String, String)
listener = ("ESELSOHR_LISTEN",)

loopback :: PortNumber -> String
loopback port = "127.0.0.1:" <> show port

authority :: FilePath -> (String, String)
authority directory = ("SSL_CERT_FILE", directory </> "authority.pem")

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
