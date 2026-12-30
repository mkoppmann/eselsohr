{- |
Module      : ServerTests
Description : HTTP tests of the application and the Warp settings

Most tests talk to the application under Warp with raw requests, and each has temporary collections of its own.

The tests of parallel requests hold them until all are inside a transaction or, for the same collection, wait for their turn.
One of them checks that each operator message is written at once, since parts could mix with those of another request.
Client and server run in the same process, whose single capability is checked here, because it shows that "Main" runs one test at a time.

'secrecyTests' make 'servedRequests' fail at each step from the bearer to the write, together with requests that match no route or that Warp rejects, and check that the secret of the bearer reaches neither the reply nor standard error of the process.
'headerTests' repeat them with headers that name another origin or carry a cookie, and expect the same replies and the same effect.
-}
module ServerTests (serverTests) where

import Bluefin.IO (effIO, runEff)
import Control.Concurrent (forkFinally, forkIO, forkIOWithUnmask, getNumCapabilities, killThread, modifyMVar, myThreadId, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar, threadDelay, tryPutMVar)
import Control.Exception (ErrorCall (..), SomeException, bracket, finally, throwIO, try)
import Control.Monad (forM, forM_, forever, join, replicateM, unless, void, when, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (nub, sort, (\\))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Eselsohr.Capability (Permission (..))
import Eselsohr.Config (Config (..), Listener (..), parsePublicOrigin)
import Eselsohr.Fetch (PublicWeb (..))
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Web.Answer (bodyLimit, importLimit, readDeclaredBody)
import Eselsohr.Web.Route (Route (..), route)
import Eselsohr.Web.Server hiding (application)
import Faults
import GHC.Conc (BlockReason (..), ThreadStatus (..), threadStatus)
import Holders
import Network.Socket (Family (..), PortNumber, SocketType (..), close, defaultProtocol, socketPair, socketToHandle)
import Network.Socket.ByteString (recv, sendAll)
import Network.Wai (Application, Request, RequestBodyLength (..), defaultRequest, pathInfo, requestBodyLength, requestMethod)
import Network.Wai.Handler.Warp (defaultSettings, openFreePort, setFork, testWithApplicationSettings, withApplicationSettings)
import Paths (osPath)
import RawHttp
import System.Directory (listDirectory)
import System.IO (Handle, IOMode (..), hClose, stderr)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, arbitrary, choose, elements, forAll, ioProperty, oneof, testProperty, vectorOf, (.&&.), (===))
import WebFixtures
import Prelude hiding (until)

serverTests :: TestTree
serverTests = testGroup "Server" [pageTests, limitTests, connectionTests, arrivalTests, boundaryTests, parallelTests, secrecyTests, headerTests, serveTests]

pageTests :: TestTree
pageTests =
    testGroup
        "Pages"
        [ testCase "the start page, the deletion notices, and the page of an invalid link" . withServer $ \send ->
            forM_ [("/", 200, "Each collection on this server opens only with a link of its own."), ("/deleted", 200, "The article was deleted"), ("/deleted/collection", 200, "Backups of the server can still contain it."), ("/collections", 404, "or what it led to was deleted.")] $ \(path, status, text) -> do
                response <- send (request "GET" path [] "")
                exchangeStatus response @?= status
                assertContains (exchangeBody response) text
                assertPageHeaders response
        , testCase "bearer routes answer like unknown paths" . withServer $ \send -> do
            unknown <- send (request "GET" "/nothing" [] "")
            responses <-
                mapM
                    send
                    [ request "GET" ("/b/" <> bearerShaped) [] ""
                    , request "POST" ("/b/" <> bearerShaped <> "/add") ["Content-Length: 0"] ""
                    , request "GET" ("/b/" <> bearerShaped <> "/") [] ""
                    , request "PUT" "/deleted" ["Content-Length: 0"] ""
                    ]
            mapM_ (\response -> (exchangeStatus response, exchangeBody response) @?= (404, exchangeBody unknown)) responses
            mapM_ (\response -> header "Location" response @?= []) responses
        , testCase "HEAD has the headers of GET and no body" . withServer $ \send -> do
            get <- send (request "GET" "/deleted" [] "")
            head' <- send (request "HEAD" "/deleted" [] "")
            exchangeStatus head' @?= 200
            assertPageHeaders head'
            header "Content-Length" head' @?= header "Content-Length" get
            exchangeBody head' @?= ""
        , testCase "a feed is the same for every Host and forwarded header" . withStored $ \_ reader ->
            forM_ [([], 200), (["If-None-Match: *"], 304)] $ \(known, status) -> do
                replies <- forM [("localhost", known), ("evil.example", known <> foreignOrigin)] $ \(host, headers) -> do
                    (Just reply, "") <- serveLogged (hostOf reader) (servedRequest host headers reader (Served "GET" "/feed" "" status))
                    assertCommonHeaders reply
                    exchangeStatus reply @?= status
                    pure (exchangeBody reply, header "ETag" reply)
                length (nub replies) @?= 1
        ]

limitTests :: TestTree
limitTests =
    testGroup
        "Body limit"
        [ testCase "a declared body over the limit is rejected before routing" . withServer $ \send -> do
            response <- send (request "POST" ("/b/" <> bearerShaped <> "/add") ["Content-Length: " <> Char8.pack (show (bodyLimit + 1))] "")
            exchangeStatus response @?= 413
            assertPageHeaders response
        , testCase "a declared body at the limit is routed, one byte more is not" . withCollections $ \_ host -> do
            statusOf (application ignoreMessages host) (declaring bodyLimit) >>= (@?= 200)
            statusOf (application ignoreMessages host) (declaring (bodyLimit + 1)) >>= (@?= 413)
        , testCase "a chunked form gets a 411, complete or cut off" . withServer $ \send -> do
            let chunked = request "POST" ("/b/" <> encodeUtf8 wellFormed <> "/add") ["Transfer-Encoding: chunked"]
            responses <- mapM (send . chunked) ["7\r\ntitle=a\r\n0\r\n\r\n", "8\r\ntitle=a"]
            map exchangeStatus responses @?= [411, 411]
            mapM_ assertPageHeaders responses
        , testCase "only a body of the declared length is read" $ do
            readChunks 0 [] >>= (@?= Just "")
            readChunks 4 ["ab", "cd"] >>= (@?= Just "abcd")
            readChunks 5 ["ab", "cd"] >>= (@?= Nothing)
            readChunks 3 ["ab", "cd", error "read beyond the declared length"] >>= (@?= Nothing)
        ]
  where
    declaring size = defaultRequest{pathInfo = ["deleted"], requestBodyLength = KnownLength size}
    readChunks declared chunks = do
        remaining <- newIORef chunks
        let next = atomicModifyIORef' remaining $ \case
                chunk : rest -> (rest, chunk)
                [] -> ([], "")
        runEff $ \io -> readDeclaredBody declared (effIO io next)

connectionTests :: TestTree
connectionTests =
    testGroup
        "Two requests on one connection, of which only the first is answered"
        [ testCase name . withCollections $ \_ host ->
            testWithApplicationSettings (serverSettings ignoreMessages defaultSettings) (pure (application ignoreMessages host)) $ \port -> do
                replies <- exchangeAll (fromIntegral port) (first <> request "GET" "/deleted" [] "")
                replies @?= [status]
        | (name, first, status) <-
            [ ("a page", request "GET" "/deleted" [] "", 200)
            , ("a form", form ["Content-Length: 7"] "title=a", 404)
            , ("a chunked form", form ["Transfer-Encoding: chunked"] "7\r\ntitle=a\r\n0\r\n\r\n", 411)
            , ("a form with two declared lengths", form ["Content-Length: 7", "Content-Length: 0"] "title=a", 400)
            , ("a chunked form with a declared length", form ["Transfer-Encoding: chunked", "Content-Length: 5"] "0\r\n\r\n", 400)
            ]
        ]
  where
    form = request "POST" ("/b/" <> encodeUtf8 wellFormed <> "/add")

arrivalTests :: TestTree
arrivalTests = testCase "connections whose request doesn’t arrive end after ten seconds, unless it is an import" . withOwner $ \owner ->
    testWithApplicationSettings (serverSettings ignoreMessages defaultSettings) (pure (serverOf owner)) $ \port -> do
        let connected = withConnection AF_INET (loopback (fromIntegral port))
            form = request "POST" ("/b/" <> encodeUtf8 wellFormed <> "/add") ["Content-Length: 100000"] ""
            file = uploadOf (bookmarkFile "<A HREF=\"https://example.com/\">Slow</A>")
        connected $ \idle -> connected $ \header' -> connected $ \body -> connected $ \slow -> do
            sendAll header' "GET / HTTP/1.1\r\nCookie: "
            sendAll body form
            sendAll slow (request "POST" (pathTo owner <> "/import") ["Content-Type: " <> uploadType, "Content-Length: " <> Char8.pack (show (ByteString.length file))] (ByteString.take 9 file))
            -- Neither small nor large parts extend the time.
            forM_ (zip [9 .. 17] (cycle [1, 4096])) $ \(second, size) -> do
                mapM_ (`sendAll` Char8.replicate size 'a') [header', body]
                sendAll slow (ByteString.take 1 (ByteString.drop second file))
                threadDelay 1000000
            forM_ [idle, header', body] $ \client -> timeout 1000 (recv client 1) >>= (@?= Nothing)
            timeout 3000000 (mapM (`recv` 1) [idle, header', body]) >>= (@?= Just ["", "", ""])
            threadDelay 1000000
            sendAll slow (ByteString.drop 18 file)
            timeout 5000000 (recv slow 65536) >>= maybe (assertFailure "no reply to the import within five seconds") (`assertContains` "1 article was added.")

boundaryTests :: TestTree
boundaryTests =
    testGroup
        "Bearer boundary"
        [ testProperty "presented text on bearer routes gets the invalid-link page and creates no file" . forAll presentedText $ \presented ->
            ioProperty . withCollections $ \path host -> do
                statuses <- mapM (statusOf (application ignoreMessages host)) (bearerRequests presented)
                files <- listDirectory path
                pure (statuses === [404, 404] .&&. files === [])
        , testCase "a well-formed bearer for an unknown collection creates no file" . withCollections $ \path host -> do
            statuses <- mapM (statusOf (application ignoreMessages host)) (bearerRequests wellFormed)
            statuses @?= [404, 404]
            listDirectory path >>= (@?= [])
        ]
  where
    bearerRequests presented =
        [ defaultRequest{pathInfo = ["b", presented]}
        , defaultRequest{requestMethod = "POST", pathInfo = ["b", presented, "add"], requestBodyLength = KnownLength 0}
        ]

presentedText :: Gen Text
presentedText =
    oneof
        [ Text.pack <$> arbitrary
        , (\collection secret -> "v2." <> collection <> "." <> secret) <$> base64 0 30 <*> base64 0 50
        , (`Text.replicate` "A") <$> choose (70, 5000)
        ]
  where
    base64 low high = choose (low, high) >>= fmap Text.pack . flip vectorOf (elements alphabet)
    alphabet = ['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "-_"

statusOf :: Application -> Request -> IO Int
statusOf app = fmap exchangeStatus . runApplication app

parallelTests :: TestTree
parallelTests =
    testGroup
        "Parallel requests"
        [ testCase "the owners of separate collections see and change only their own" . withCollections $ \_ host -> do
            owners <- mapM (const (newOwner host)) numbers

            meet <- newBarrier (length owners)
            replies <- serveHost host{hostClock = meet >> hostClock host} $ \send ->
                inParallel . flip map (zip numbers owners) $ \(number, owner) ->
                    forM rounds $ \size -> do
                        let body = "url=https%3A%2F%2Fexample.com%2F" <> shown size <> "&title=" <> title number size
                        added <- send (request "POST" (pathTo owner <> "/add") ["Content-Length: " <> shown (ByteString.length body)] body)
                        page <- send (request "GET" (pathTo owner) [] "")
                        pure (added, page)

            forM_ (zip3 numbers owners replies) $ \(number, owner, received) ->
                forM_ (zip rounds received) $ \(size, (added, page)) -> do
                    (exchangeStatus added, header "Location" added) @?= (303, [pathTo owner <> "?added"])
                    exchangeStatus page @?= 200
                    titlesIn page @?= [title number n | n <- [1 .. size]]
        , testCase "holders of one collection see only what their own links permit" . withOwner $ \owner -> do
            let (first', second') = (article 1 "First", article 2 "Second")
            store owner [first', second']
            [readerOfFirst, reader, readerOfSecond] <- forM [Just first', Nothing, Just second'] $ \shared -> addLink owner (permitting [ReadArticles]){onlyFor = shared}
            -- The first or the last of them arrives last. It reads one article, so a request that gets its rights by mistake fails.
            let holders = [readerOfFirst, owner, reader, readerOfSecond]
            alone <- mapM (fmap exchangeBody . open) holders
            length (nub alone) @?= length holders

            together <- withQueueingServer (hostOf owner) (length holders) $ \send ->
                inParallel . flip map holders $ \holder ->
                    forM rounds . const $ send (request "GET" (pathTo holder) [] "")
            map (map exchangeBody) together @?= map (replicate (length rounds)) alone
        , testCase "operator messages of requests that fail at once stay whole" . withCollections $ \_ host -> do
            owners <- mapM (const (newOwner host)) numbers
            forM_ owners (`storeCorrupt` numberedArticle 1)
            meet <- newBarrier (length owners)

            written <- withPackets $ \handle receive -> do
                let app = application (writeMessage handle) host{hostClock = meet >> hostClock host}
                -- Without a receiver, messages in many packets would fill the socket, and the requests couldn’t finish.
                _ <- forkIO . void . inParallel $ map (statusOf app . (`requestTo` "")) owners
                replicateM (length owners) receive

            sort written @?= sort (map (lineAbout "has corrupt data") owners)
        , testCase "client and server share one capability" $ getNumCapabilities >>= (@?= 1)
        ]
  where
    numbers = [1 .. 8] :: [Int]
    rounds = [1 .. 3] :: [Int]
    title number size = "Article-" <> shown size <> "-of-" <> shown number
    shown = Char8.pack . show @Int
    titlesIn page = [title number size | number <- numbers, size <- rounds, (title number size <> "</a>") `ByteString.isInfixOf` exchangeBody page]

-- | Let requests to one collection, whose operations take turns, alternate: the first operation ends only when this many requests have arrived and the others wait for their turn, or after two seconds.
withQueueingServer :: CollectionHost -> Int -> ((ByteString -> IO Exchange) -> IO a) -> IO a
withQueueingServer host parties action = do
    arrived <- newIORef []
    let app received answer = do
            thread <- myThreadId
            atomicModifyIORef' arrived (\threads -> (thread : threads, ()))
            application ignoreMessages host{hostClock = hold thread >> hostClock host} received answer
        hold thread = do
            threads <- readIORef arrived
            when (thread `elem` threads) $ do
                void . timeout 2000000 $ awaitOthers thread
                writeIORef arrived []
        awaitOthers thread = do
            others <- filter (/= thread) <$> readIORef arrived
            waiting <- mapM (fmap (== ThreadBlocked BlockedOnMVar) . threadStatus) others
            unless (length others == parties - 1 && and waiting) (threadDelay 1000 >> awaitOthers thread)

    serveApplication app action

-- | An unbuffered handle, like standard error, that sends every write as a packet of its own, and an action that receives the next packet.
withPackets :: (Handle -> IO ByteString -> IO a) -> IO a
withPackets use = do
    (sender, receiver) <- socketPair AF_UNIX Datagram defaultProtocol
    let receive = timeout 5000000 (recv receiver 4096) >>= maybe (assertFailure "no message within five seconds") pure
    bracket (socketToHandle sender WriteMode) hClose $ \handle -> use handle receive `finally` close receiver

-- | Run the actions at the same time and collect their results, or rethrow the first exception in their order.
inParallel :: [IO a] -> IO [a]
inParallel actions = do
    results <- forM actions $ \action -> do
        result <- newEmptyMVar
        _ <- forkFinally action (putMVar result)
        pure result
    mapM (takeMVar >=> either throwIO pure) results

-- | An action that returns as soon as this many threads wait in it, or after two seconds, so that a test with fewer requests than expected fails with their responses.
newBarrier :: Int -> IO (IO ())
newBarrier parties = do
    waiting <- newMVar []
    pure . join . modifyMVar waiting $ \gates ->
        if length gates + 1 == parties
            then pure ([], mapM_ (`putMVar` ()) gates)
            else do
                gate <- newEmptyMVar
                pure (gate : gates, void (timeout 2000000 (takeMVar gate)))

secrecyTests :: TestTree
secrecyTests =
    testGroup
        "Secrecy of links"
        [ testCase "a denied link" . withStored $ \owner _ -> do
            expired <- addLink owner (permitting everything){until = day 0}
            forM_ [owner{bearerOf = bearerOf owner <> "."}, owner{bearerOf = wellFormed}, stranger owner, expired] $ \holder -> allFail holder 404 ""
        , testCase "a path or method outside the route table" . withStored $ \owner _ ->
            forM_ [("GET", "/"), ("GET", "/unknown"), ("PUT", "/add"), ("POST", ""), ("DELETE", ""), ("POST", "/unknown")] $ \(method, path) ->
                assertSecret owner (requestAt "evil.example" method (pathTo owner <> path) ("Content-Length: 0" : foreignOrigin) "") (Just 404) ""
        , testCase "the served requests contain every page and action of a link" $ do
            let routed method path = route method ["b", "bearer", decodeUtf8 (ByteString.drop 1 path)]
                shown = [servedPath served | served <- servedRequests, servedMethod served == "GET"]
            [minBound .. maxBound] \\ [action | path <- servedActions, Just (BearerAction _ action) <- [routed "POST" path]] @?= []
            [page | path <- servedActions, path `notElem` shown, Just page <- [routed "GET" path], page /= BearerPage "bearer"] @?= []
        , testCase "a rejected body" . withStored $ \owner _ ->
            forM_ servedActions $ \path -> do
                let rejected headers body = assertSecret owner (requestAt "evil.example" "POST" (pathTo owner <> path) (headers <> foreignOrigin) body)
                rejected ["Content-Length: " <> Char8.pack (show ((if path == "/import" then importLimit else bodyLimit) + 1))] "" (Just 413) ""
                rejected ["Transfer-Encoding: chunked"] "7\r\ntitle=a\r\n0\r\n\r\n" (Just 411) ""
                rejected ["Content-Length: 21"] "title=%FF&confirm=%FF" (Just 400) ""
                rejected ["Content-Length: 9"] "title=" Nothing ""
        , testCase "a busy collection" . withStored $ \owner _ ->
            holdExclusive owner $ allFail owner 503 ""
        , testCase "a corrupt collection" . withStored $ \owner _ -> do
            damage owner "DELETE FROM collection_meta"
            allFail owner 500 (lineAbout "has corrupt data" owner)
        , testCase "an unavailable collection" . withStored $ \owner _ -> do
            damage owner "PRAGMA user_version = 99"
            allFail owner 500 (lineAbout "is unavailable" owner)
        , testCase "a corrupt article, for each request that reads it" . withStored $ \owner _ -> do
            damage owner "UPDATE article SET title = ' Stored '"
            forM_ [served | served <- servedRequests, (servedPath served, servedStatus served) `notElem` [("/add", 303), ("/link", 200), ("/links", 200), ("/import", 200), ("/import", 422), ("/links", 303), ("/open", 404), ("/delete", 303), ("/delete-collection", 303)]] $ \served ->
                fails owner served 500 (lineAbout "has corrupt data" owner)
        , testCase "a collection that can be read but not written" . withStored $ \owner _ -> do
            forM_ ((,) <$> ["article", "capability"] <*> ["INSERT", "UPDATE", "DELETE"]) $ \(table, event) ->
                damage owner ("CREATE TRIGGER reject_" <> table <> event <> " BEFORE " <> event <> " ON " <> table <> " BEGIN SELECT RAISE(ABORT, 'rejected'); END")
            -- The import finds nothing new.
            forM_ [served | served <- servedRequests, servedMethod served == "POST", servedPath served /= "/import", servedStatus served < 400] $ \served ->
                fails owner served 500 (lineAbout "is unavailable" owner)
        , testCase "an opening that fails" . withStored $ \owner _ -> do
            recipient <- addLink owner (unopened (permitting [ReadArticles]))
            let failing holder = fails holder (Served "POST" "/open" ("opening=" <> openingValue) 303)
            holdExclusive owner $ failing recipient 503 ""
            holdWriteLock owner $ failing recipient 503 ""
            failing (recipient `withClock` throwIO (ErrorCall (Char8.unpack (pathTo recipient <> openingValue)))) 500 "A request failed with an exception of type ErrorCall.\n"
            damage owner "CREATE TRIGGER reject_opening BEFORE UPDATE ON capability BEGIN SELECT RAISE(ABORT, 'rejected'); END"
            failing recipient 500 (lineAbout "is unavailable" owner)
            damage owner "DELETE FROM collection_meta"
            failing recipient 500 (lineAbout "has corrupt data" owner)
        , testCase "an unexpected exception whose text contains the link" . withStored $ \owner _ ->
            allFail (owner `withClock` throwIO (ErrorCall ("failed for " <> Char8.unpack (pathTo owner)))) 500 "A request failed with an exception of type ErrorCall.\n"
        , testCase "a request that Warp rejects itself" . withStored $ \owner _ -> do
            let rejected rest = assertSecret owner ("GET " <> pathTo owner <> rest)
            rejected "\r\n\r\n" Nothing ""
            rejected " HTTX/1.1\r\n\r\n" (Just 400) ""
            rejected " HTTP/1.1\r\nHost: localhost\r\n" (Just 400) ""
            rejected (" HTTP/1.1\r\nHost: localhost\r\nGET " <> pathTo owner <> " HTTP/1.1\r\n\r\n") (Just 400) ""
            rejected (" HTTP/1.1\r\nHost: localhost\r\nX-Filler: " <> ByteString.replicate (51 * 1024) 97 <> "\r\n\r\n") (Just 400) ""
        , testCase "the start of an HTTP/2 connection" . withStored $ \owner _ ->
            assertSecret owner "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n" (Just 400) ""
        ]
  where
    servedActions = nub [servedPath served | served <- servedRequests, servedMethod served == "POST"]
    -- Every request that the owner may send fails before its route does anything of its own.
    allFail holder status message =
        forM_ [served | served <- servedRequests, servedStatus served < 400] $ \served -> fails holder served status message
    fails holder served = assertSecret holder (servedRequest "evil.example" foreignOrigin holder served) . Just

headerTests :: TestTree
headerTests =
    testGroup
        "Request headers"
        [ testCase name . forM_ ((,) <$> [True, False] <*> servedRequests) $ \(known, served) -> do
            plain <- outcome "localhost" (const []) known served
            changed <- outcome host headers known served
            assertEqual (describe known served) plain changed
        | (name, host, headers) <-
            [ ("another origin", "evil.example", const foreignOrigin)
            , ("Origin: null, as browsers send it", "localhost", const ["Origin: null", "Sec-Fetch-Site: same-origin", "Sec-Fetch-Mode: navigate", "Sec-Fetch-Dest: document"])
            , ("a page of another site", "localhost", const ["Origin: https://evil.example", "Referer: https://evil.example/", "Sec-Fetch-Site: cross-site", "Sec-Fetch-Mode: navigate", "Sec-Fetch-Dest: iframe"])
            , ("a valid bearer outside the path", "localhost", \bearer -> ["Cookie: bearer=" <> bearer, "Authorization: Bearer " <> bearer])
            ]
        ]
  where
    -- The reply to the owner or to someone who guesses, and the page of a reader afterward.
    outcome host headers known served = withStored $ \owner reader -> do
        let holder = if known then owner else stranger owner

        before <- exchangeBody <$> open reader
        (reply, written) <- serveLogged (hostOf owner) (servedRequest host (headers (encodeUtf8 (bearerOf owner))) holder served)
        after <- exchangeBody <$> open reader

        let expected = (Just (if known then servedStatus served else 404), "", known && servedStatus served == 303)
        assertEqual (describe known served) expected (exchangeStatus <$> reply, written, after /= before)
        mapM_ assertCommonHeaders reply
        pure ((\response -> response{exchangeHeaders = filter ((/= "Date") . fst) (exchangeHeaders response)}) <$> reply, after)
    describe known served = (if known then "the owner sends " else "a stranger sends ") <> show served

serveTests :: TestTree
serveTests =
    testGroup
        "Serving until a stop"
        [ testCase "serve announces its public origin, writes nothing else, and passes on the handler that finds titles" . withStored $ \owner _ -> do
            let accepted = [served | served <- servedRequests, servedStatus served < 400]

            ((port, replies), written) <- capturingStandardError . serving (hostOf owner) $ \port stop -> do
                replies <- forM accepted $ exchange port . servedRequest "evil.example" foreignOrigin owner
                (port, replies) <$ stop

            map exchangeStatus replies @?= map servedStatus accepted
            mapM_ ((`assertContains` "Title (optional)") . exchangeBody) (take 1 replies)
            written @?= "Eselsohr listens on 127.0.0.1:" <> Char8.pack (show port) <> " for https://example.org.\n"
        , testCase "serve ends after the transactions of cancelled requests are rolled back" . withStored $ \owner _ -> do
            reached <- newEmptyMVar
            let waiting = putMVar reached () >> forever (threadDelay 1000000)
                body = "url=https%3A%2F%2Fexample.com%2Fnew&title=New"

            -- The transaction waits at its clock, and its end takes longer than that of the server would without waiting for it.
            reply <- newEmptyMVar
            (_, written) <- capturingStandardError . serving (hostOf owner){hostClock = waiting `finally` threadDelay 500000} $ \port stop -> do
                _ <- forkFinally (exchangeLate port (pathTo owner <> "/add") (ByteString.length body) (pure body)) (putMVar reply)
                takeMVar reached
                stop

            holdExclusive owner (pure ())
            takeMVar reply >>= either throwIO (@?= Nothing)
            length (Char8.lines written) @?= 1
        ]

-- | Serve a host with operator messages on standard error, and return once the server has ended.
serving :: CollectionHost -> (PortNumber -> IO () -> IO a) -> IO a
serving host use = do
    (port, reserved) <- openFreePort
    close reserved
    origin <- either (assertFailure . show) pure (parsePublicOrigin "https://example.org")
    started <- newEmptyMVar
    stopped <- newEmptyMVar
    ended <- newEmptyMVar
    let config = Config (osPath "unused") (PortListener "127.0.0.1" port) origin 5000
        logMessage message = writeMessage stderr message >> void (tryPutMVar started ())
        server = serve (const (pure Nothing)) config host (Just (\_ -> PublicWeb (\_ -> pure Nothing))) logMessage (readMVar stopped)
        within seconds failure action = timeout (seconds * 1000000) action >>= maybe (assertFailure failure) pure

    bracket (forkIOWithUnmask (\unmask -> try @SomeException (unmask server) >>= putMVar ended)) killThread $ \_ -> do
        within 5 "the server did not start within five seconds" (takeMVar started)
        result <- use (fromIntegral port) (putMVar stopped ())
        within 10 "the server did not end within ten seconds" (takeMVar ended) >>= either throwIO pure
        pure result

foreignOrigin :: [ByteString]
foreignOrigin = ["X-Forwarded-Host: evil.example", "X-Forwarded-Proto: http", "X-Forwarded-Prefix: /evil", "Forwarded: host=evil.example;proto=http"]

-- | A request to a route of a link, and the status that the owner receives.
data Served = Served
    { servedMethod :: ByteString
    , servedPath :: ByteString
    , servedBody :: ByteString
    , servedStatus :: Int
    }
    deriving stock (Show)

{- | The requests of an owner to each served route of a link, one for each kind of reply.

In a new collection of 'withStored', each request with the status 303 changes what the reader sees, and all others change nothing.
Each status is the same after the requests before it, so every edit that succeeds has an article of its own.
-}
servedRequests :: [Served]
servedRequests =
    [ Served "GET" "" "" 200
    , Served "GET" "?added" "" 200
    , Served "GET" "/add" "" 200
    , Served "GET" "/delete" "" 200
    , Served "GET" "/link" "" 200
    , Served "GET" ("/link?article=" <> stored) "" 200
    , Served "GET" "/links" "" 200
    , Served "GET" "/delete-collection" "" 200
    , Served "GET" "/import" "" 200
    , Served "GET" "/export" "" 200
    , Served "GET" "/open" "" 200
    , Served "GET" "/feed" "" 200
    , Served "GET" "?opened" "" 200
    , Served "POST" "/add" "url=https%3A%2F%2Fexample.com%2Fnew&title=New" 303
    , Served "POST" "/add" "url=https%3A%2F%2Fexample.com%2F1&title=New" 409
    , Served "POST" "/add" "url=&title=" 422
    , Served "POST" "/edit" ("edition=" <> stored <> ".0&title=New&tags=new") 303
    , Served "POST" "/edit" ("edition=" <> stored <> ".0&title=") 422
    , Served "POST" "/edit" ("edition=" <> stored <> ".1&tags=new") 409
    , Served "POST" "/edit" ("edition=" <> stored <> ".9223372036854775808&tags=new") 409
    , Served "POST" "/state" ("read=" <> otherStored <> ".0") 303
    , Served "POST" "/state" ("read=" <> otherStored <> ".1") 409
    , Served "POST" "/state" ("read=" <> otherStored <> ".9223372036854775808") 409
    , Served "POST" "/link" ("permission=read&scope=" <> stored <> "&days=7") 200
    , Served "POST" "/link" "permission=read&scope=123e4567-e89b-42d3-a456-426614174009&days=7" 409
    , Served "POST" "/open" ("opening=" <> openingValue) 404
    , Served "POST" "/delete" ("article=" <> otherStored) 303
    , Served "POST" "/links" ("link=" <> storedReader) 303
    , Served "POST" "/import" (uploadOf (bookmarkFile "<A HREF=\"https://example.com/1\">Stored</A>")) 200
    , Served "POST" "/import" (uploadOf "") 422
    , Served "POST" "/delete-collection" "" 422
    , Served "POST" "/delete-collection" "confirm=yes" 303
    ]

servedRequest :: ByteString -> [ByteString] -> Holder -> Served -> ByteString
servedRequest host headers holder served =
    requestAt host (servedMethod served) (pathTo holder <> servedPath served) (size : kind : headers) (servedBody served)
  where
    size = "Content-Length: " <> Char8.pack (show (ByteString.length (servedBody served)))
    kind = "Content-Type: " <> if servedPath served == "/import" then uploadType else "application/x-www-form-urlencoded"

pathTo :: Holder -> ByteString
pathTo holder = "/b/" <> encodeUtf8 (bearerOf holder)

lineAbout :: Text -> Holder -> ByteString
lineAbout problem holder = encodeUtf8 (messageAbout holder problem) <> "\n"

-- | The owner of a collection with two articles, and a reader of it. Each such collection is the same, also after the same requests, because the time and all random values are fixed.
withStored :: (Holder -> Holder -> IO a) -> IO a
withStored use = withCollections $ \_ host -> do
    let fixed byte = host{hostClock = pure (day 1), hostRandomBytes = pure . (`ByteString.replicate` byte)}
    owner <- newOwner (fixed 1)
    store owner [article 1 "Stored", article 2 "Other"]
    reader <- addLink owner{hostOf = fixed 2} (permitting [ReadArticles])
    use owner{hostOf = fixed 3} reader{hostOf = fixed 3}

-- | The identifiers of the articles and of the reader’s link in 'withStored'.
stored, otherStored, storedReader :: ByteString
stored = encodeUtf8 (identifierOf (article 1 ""))
otherStored = encodeUtf8 (identifierOf (article 2 ""))
storedReader = "123e4567-e89b-42d3-a456-020202020202"

{- | Check the status of the reply, if there is one, and all that reaches standard error.
The secret of the link and the submitted value of an opening may appear in neither, and the reply may not name the origin of 'foreignOrigin'.
-}
assertSecret :: Holder -> ByteString -> Maybe Int -> ByteString -> Assertion
assertSecret holder sent status written = do
    (reply, logged) <- serveLogged (hostOf holder) sent
    assertEqual (Char8.unpack (ByteString.take 400 sent)) (status, written) (exchangeStatus <$> reply, logged)
    forM_ reply $ \response -> do
        assertPageHeaders response
        forM_ [secret, openingValue, "evil.example"] $ \text ->
            assertBool ("the reply contains " <> Char8.unpack text) . not $
                any (text `ByteString.isInfixOf`) (exchangeBody response : map snd (exchangeHeaders response))
  where
    secret = encodeUtf8 (Text.splitOn "." (bearerOf holder) !! 2)

-- | A well-formed value for the opening of a one-time link.
openingValue :: ByteString
openingValue = ByteString.replicate 64 97

-- | A bearer that parses but names no existing collection.
wellFormed :: Text
wellFormed = "v2.Ej5FZ-ibQtOkVkJmFBdAAA.AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8"

bearerShaped :: ByteString
bearerShaped = "v2.AAAAAAAAAAAAAAAAAAAAAA.secretsecretsecretsecretsecretsecretsecr"

withServer :: ((ByteString -> IO Exchange) -> IO a) -> IO a
withServer action = withCollections $ \_ host -> serveHost host action

serveHost :: CollectionHost -> ((ByteString -> IO Exchange) -> IO a) -> IO a
serveHost = serveApplication . application ignoreMessages

serveApplication :: Application -> ((ByteString -> IO Exchange) -> IO a) -> IO a
serveApplication app action =
    testWithApplicationSettings (serverSettings ignoreMessages defaultSettings) (pure app) $ \port ->
        action (exchange (fromIntegral port))

{- | Serve one connection with the operator messages on standard error, as in production, and return the reply, if there is one, and all that reaches standard error.
Warp can call its exception hook after it closed the connection, so the result is complete once the thread of the connection has ended.
An exception that ends this thread fails the test, since GHC would print its text.
-}
serveLogged :: CollectionHost -> ByteString -> IO (Maybe Exchange, ByteString)
serveLogged host sent = capturingStandardError $ do
    ended <- newEmptyMVar
    let settings =
            setFork
                (\connection -> void $ forkIOWithUnmask (\unmask -> try (connection unmask) >>= putMVar ended))
                (serverSettings (writeMessage stderr) defaultSettings)

    withApplicationSettings settings (pure (application (writeMessage stderr) host)) $ \port -> do
        reply <- exchangeMaybe (fromIntegral port) sent
        outcome <- timeout 5000000 (takeMVar ended) >>= maybe (assertFailure "the connection did not end within five seconds") pure
        either (throwIO @SomeException) pure outcome
        pure reply

assertPageHeaders :: Exchange -> Assertion
assertPageHeaders response = do
    assertCommonHeaders response
    header "Content-Type" response @?= ["text/html; charset=utf-8"]

assertCommonHeaders :: Exchange -> Assertion
assertCommonHeaders response = do
    mapM_ (\(name, value) -> (name, header name response) @?= (name, [value])) securityHeaders
    header "Set-Cookie" response @?= []
