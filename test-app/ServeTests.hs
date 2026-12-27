{- |
Module      : ServeTests
Description : Tests of the listeners, the settings, and the messages of the server
-}
module ServeTests (serveTests) where

import Assertions (requireJust)
import Control.Concurrent (forkFinally, newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Exception (bracket, throwIO)
import Control.Monad (forM_, replicateM, replicateM_, (>=>))
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Text qualified as Text
import Data.Time (getCurrentTime)
import Database (withConnection)
import Eselsohr.Id (parseCollectionId)
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store.SQLite.Bearer (newBearer)
import Eselsohr.Store.SQLite.Codec (fromTimestamp)
import Executable
import Network.Socket (Family (..), SockAddr (..), SocketType (..), bind, close, defaultProtocol, listen, socket, withFdSocket)
import Network.Wai.Handler.Warp (openFreePort)
import RawHttp (Exchange (..), exchange, exchangeMaybe, exchangeThrough, header, request)
import RunningServer
import System.Directory (createDirectory, removeDirectory, removeFile, renameDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (accessModes, fileMode, getFileStatus, intersectFileModes)
import System.Posix.IO (FdOption (..), dup, fdToHandle, queryFdOption)
import System.Posix.Types (Fd (..))
import System.Process (CreateProcess (..), StdStream (..))
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

serveTests :: TestTree
serveTests =
    testGroup
        "Serving collections"
        [ testCase "the server adds articles with the current time and prints only its address" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            before <- getCurrentTime

            page <- serving directory port $ do
                forM_ ["first", "second"] $ add port owner >=> (@?= 303)
                visit port owner
            after <- getCurrentTime

            exchangeStatus page @?= 200
            forM_ ["first", "second"] $ \name ->
                assertBool (Char8.unpack name <> " is missing") (("href=\"https://example.com/" <> name <> "\"") `ByteString.isInfixOf` exchangeBody page)
            stored <- withConnection (storedPath directory owner) $ \connection ->
                SQL.query_ connection "SELECT created_at FROM article ORDER BY url"
            let times = [before] <> map (fromTimestamp . SQL.fromOnly) stored <> [after]
            assertBool (show times) (length times == 4 && and (zipWith (<) times (drop 1 times)))
        , testCase "the server adds articles up to the configured quota" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            let server = (serverOn (loopbackAddress port)){serverVariables = [("ESELSOHR_COLLECTION_QUOTA", "2")]}
            servingOn directory server (mapM (add port owner) ["first", "second", "third"]) >>= (@?= [303, 303, 409])
        , testCase "an article gets its URL as a title if no other one is found" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            page <- serving directory port $ do
                added <- post port (ownerPage owner <> "/add") untitled
                (exchangeStatus added, header "Location" added) @?= (303, [ownerPage owner <> "?added"])
                visit port owner
            assertBool (Char8.unpack (exchangeBody page)) (">http://127.0.0.1/page</a>" `ByteString.isInfixOf` exchangeBody page)
        , testCase "without certificates, the server reports this and requires a title" . withData $ \directory -> do
            removeFile (snd (authority directory))
            owner <- createOwner directory
            port <- freePort
            let warning = "No certificates of trusted authorities were found, so no titles are fetched, and every new article needs one. Install them, or name their file in SSL_CERT_FILE, and start Eselsohr again. If SSL_CERT_FILE or SSL_CERT_DIR is set, the server reads only what it names."
            servingOn directory (serverOn (loopbackAddress port)){serverWarnings = [warning]} $ do
                post port (ownerPage owner <> "/add") untitled >>= (@?= 422) . exchangeStatus
                add port owner "first" >>= (@?= 303)
        , testCase "the server answers through a Unix socket, whose user and group alone can connect, also after a crash" . withData $ \directory -> do
            owner <- createOwner directory
            let path = directory </> "socket"
                crash process = getFileStatus path >>= (@?= 0o660) . intersectFileModes accessModes . fileMode >> kill process
            forM_ [crash, stop] $ \end -> do
                page <- servingOn directory (serverOn path){serverEnd = end} (exchangeThrough path (request "GET" (ownerPage owner) [] ""))
                exchangeStatus page @?= 200
                assertBool (Char8.unpack (exchangeBody page)) ("Title (optional)" `ByteString.isInfixOf` exchangeBody page)
        , testCase "a collections directory that was removed or replaced is a fault that the operator learns about" . withData $ \directory -> do
            owner <- createOwner directory
            collection <- requireJust (parseCollectionId (Text.pack someCollection))
            stranger <- requireJust (newBearer collection (ByteString.replicate 32 1))
            port <- freePort
            let collections = directory </> "collections"
                elsewhere = directory </> "elsewhere"
                statusOfBoth = statusesOf port [owner, stranger]
            (statuses, reported) <- servingAs directory (serverOn (loopbackAddress port)) $ do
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
            let unavailable bearer = "Collection " <> identifierOf bearer <> " is unavailable."
            reported @?= ("", Char8.unlines (map unavailable [owner, stranger, owner, stranger]))
        , testCase "a connection beyond the limit waits until another one ends" . withData $ \directory -> do
            port <- freePort
            serving directory port $ do
                -- Each of them has to give its place back.
                replicateM_ places (exchangeMaybe port "malformed\r\n\r\n")
                bracket (replicateM places (connecting port)) (mapM_ close) $ \idle -> do
                    answered <- newEmptyMVar
                    _ <- forkFinally (exchange port (request "GET" "/" [] "")) (putMVar answered)
                    early <- timeout 300000 (readMVar answered)
                    assertBool "the server took too many connections" (null early)
                    mapM_ close (take 1 idle)
                    takeMVar answered >>= either throwIO ((@?= 404) . exchangeStatus)
        , testCase "a second server leaves the socket to the first one" . withData $ \directory -> do
            owner <- createOwner directory
            let path = directory </> "socket"
            page <- servingOn directory (serverOn path) $ do
                serveOn path directory >>= (@?= occupied path "another process listens there")
                exchangeThrough path (request "GET" (ownerPage owner) [] "")
            exchangeStatus page @?= 200
        , testCase "a file in the place of the socket stops the server and stays" . withData $ \directory -> do
            let path = directory </> "socket"
            writeFile path "contents"
            serveOn path directory >>= (@?= occupied path "the file there is not a socket")
            readFile path >>= (@?= "contents")
        , testCase "a socket in a missing directory stops the server, which names its path" . withData $ \directory -> do
            -- The temporary directories of macOS leave only a few characters for a path.
            let path = directory </> "no" </> "socket"
            serveOn path directory >>= (@?= failed ("The server stopped: " <> Char8.pack path <> ": Network.Socket.bind: does not exist (No such file or directory)"))
        , testCase "an occupied address stops the server" . withData $ \directory ->
            bracket openFreePort (close . snd) $ \(port, _) -> do
                finished <- serveOn (loopbackAddress (fromIntegral port)) directory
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
                    let server = (serverOn address){serverListener = "systemd", serverCommand = \command -> passingSocket "1" command{std_in = UseHandle given}}
                    answer <- servingOn directory server $ do
                        -- Otherwise, the wait for a connection could stop the whole server.
                        withFdSocket passed ((`queryFdOption` NonBlockingRead) . Fd) >>= assertBool "the socket blocks"
                        use
                    exchangeStatus answer @?= 200
            bracket (socket AF_UNIX Stream defaultProtocol) close $ \passed -> do
                bind passed (SockAddrUnix path)
                answers passed path (exchangeThrough path page)
            bracket openFreePort (close . snd) $ \(port, passed) ->
                answers passed (loopbackAddress (fromIntegral port)) (exchange (fromIntegral port) page)
        , testCase "without exactly one socket for its process from systemd, the server stops" . withData $ \directory -> do
            let start changed variables = runAs changed (listenAddress "systemd" : variables <> usable directory) ["serve"]
            finished <- sequence [start id [], start id [("LISTEN_PID", "1"), ("LISTEN_FDS", "1")], start (passingSocket "2") []]
            finished @?= replicate 3 (failed "The server stopped: listen: does not exist (systemd has to pass exactly one socket)")
        ]
  where
    usable directory = [dataDirectory directory, publicOrigin, authority directory]
    serveOn address directory = run (listenAddress address : usable directory) ["serve"]
    occupied path reason = failed ("The server stopped: " <> Char8.pack path <> ": listen: resource busy (" <> reason <> ")")
    -- The server refuses to fetch from this address.
    untitled = "url=http%3A%2F%2F127.0.0.1%2Fpage&title="
