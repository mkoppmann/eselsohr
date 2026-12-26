{- |
Module      : ServerTests
Description : HTTP tests of the application and the Warp settings

Most tests start the application under Warp on an ephemeral port for the duration of the test and talk to it with raw requests; the body limit, the bearer boundary, and the operator messages of parallel requests are also checked by calling the application directly.
Each test serves temporary collections directories of its own.
The tests check the security headers on page and error responses, HEAD without a body, the declared body length and its limit, that a connection ends with the first response, and that presented text on bearer routes creates no file.
The tests of parallel requests present several bearers at once, for separate collections and for the same one, and hold the requests until all of them are inside a transaction or, for the same collection, wait for their turn.
One of them makes these requests fail and checks that each operator message is written at once, since parts could mix with those of another request.
Client and server run in the same process, whose single capability is checked here, because it shows that "Main" runs one test at a time.

The tests of links send the requests of 'servedRequests', which cover every served route.
'secrecyTests' make them fail at each step from the bearer to the write, together with requests that match no route or that Warp rejects, and check that the secret reaches neither the reply nor standard error of the process.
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
import Data.List (nub, sort)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Config (Config (..), Listener (..), parsePublicOrigin)
import Eselsohr.Fetch (PublicWeb (..))
import Eselsohr.Id (renderCollectionId)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Web.Answer (bodyLimit, readDeclaredBody)
import Eselsohr.Web.Server hiding (application)
import GHC.Conc (BlockReason (..), ThreadStatus (..), threadStatus)
import Network.Socket (Family (..), PortNumber, SocketType (..), close, defaultProtocol, socketPair, socketToHandle)
import Network.Socket.ByteString (recv, sendAll)
import Network.Wai (Application, Request, RequestBodyLength (..), defaultRequest, pathInfo, requestBodyLength, requestMethod)
import Network.Wai.Handler.Warp (defaultSettings, openFreePort, setFork, testWithApplicationSettings, withApplicationSettings)
import RawHttp
import System.Directory (listDirectory)
import System.IO (Handle, IOMode (..), hClose, stderr)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, arbitrary, choose, elements, forAll, ioProperty, oneof, testProperty, vectorOf, (.&&.), (===))
import WebFixtures

serverTests :: TestTree
serverTests = testGroup "Server" [pageTests, limitTests, connectionTests, arrivalTests, boundaryTests, parallelTests, secrecyTests, headerTests, serveTests]

pageTests :: TestTree
pageTests =
    testGroup
        "Pages"
        [ testCase "the deletion notices" . withServer $ \send -> forM_ ["/deleted", "/deleted/collection"] $ \path -> do
            response <- send (request "GET" path [] "")
            rawStatus response @?= 200
            assertPageHeaders response
        , testCase "an unknown path is an invalid link" . withServer $ \send -> do
            response <- send (request "GET" "/collections" [] "")
            rawStatus response @?= 404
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
            mapM_ (\response -> (rawStatus response, rawBody response) @?= (404, rawBody unknown)) responses
            mapM_ (\response -> header "Location" response @?= []) responses
        , testCase "HEAD has the headers of GET and no body" . withServer $ \send -> do
            get <- send (request "GET" "/deleted" [] "")
            head' <- send (request "HEAD" "/deleted" [] "")
            rawStatus head' @?= 200
            assertPageHeaders head'
            header "Content-Length" head' @?= header "Content-Length" get
            rawBody head' @?= ""
        ]

limitTests :: TestTree
limitTests =
    testGroup
        "Body limit"
        [ testCase "a declared body over the limit is rejected before routing" . withServer $ \send -> do
            response <- send (request "POST" ("/b/" <> bearerShaped <> "/add") ["Content-Length: " <> Char8.pack (show (bodyLimit + 1))] "")
            rawStatus response @?= 413
            assertPageHeaders response
        , testCase "a declared body at the limit is routed, one byte more is not" . withCollections $ \_ host -> do
            statusOf (application ignoreMessages host) (declaring bodyLimit) >>= (@?= 200)
            statusOf (application ignoreMessages host) (declaring (bodyLimit + 1)) >>= (@?= 413)
        , testCase "a chunked form gets a 411, complete or cut off" . withServer $ \send -> do
            let chunked = request "POST" ("/b/" <> encodeUtf8 wellFormed <> "/add") ["Transfer-Encoding: chunked"]
            responses <- mapM (send . chunked) ["7\r\ntitle=a\r\n0\r\n\r\n", "8\r\ntitle=a"]
            map rawStatus responses @?= [411, 411]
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
arrivalTests = testCase "connections whose request doesn’t arrive end after ten seconds" . withCollections $ \_ host ->
    testWithApplicationSettings (serverSettings ignoreMessages defaultSettings) (pure (application ignoreMessages host)) $ \port -> do
        let connected = withConnection AF_INET (loopback (fromIntegral port))
            form = request "POST" ("/b/" <> encodeUtf8 wellFormed <> "/add") ["Content-Length: 100000"] ""
        connected $ \idle -> connected $ \header' -> connected $ \body -> do
            sendAll header' "GET / HTTP/1.1\r\nCookie: "
            sendAll body form
            -- Neither small nor large parts extend the time.
            forM_ (take 9 (cycle [1, 4096])) $ \size -> do
                mapM_ (`sendAll` Char8.replicate size 'a') [header', body]
                threadDelay 1000000
            forM_ [idle, header', body] $ \client -> timeout 1000 (recv client 1) >>= (@?= Nothing)
            timeout 3000000 (mapM (`recv` 1) [idle, header', body]) >>= (@?= Just ["", "", ""])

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

-- | Arbitrary text, text shaped like a bearer with wrong field lengths, and oversized text.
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

-- | The status of the response that the application gives directly, without a listener.
statusOf :: Application -> Request -> IO Int
statusOf app = fmap exchangeStatus . runApplication app

parallelTests :: TestTree
parallelTests =
    testGroup
        "Parallel requests"
        [ testCase "bearers of separate collections see and change only their own" . withCollections $ \_ host -> do
            owners <- mapM (const (ownerToken <$> newCollection host)) numbers

            meet <- newBarrier (length owners)
            replies <- serveHost host{hostClock = meet >> hostClock host} $ \send ->
                inParallel . flip map (zip numbers owners) $ \(number, owner) ->
                    forM rounds $ \size -> do
                        let body = "url=https%3A%2F%2Fexample.com%2F" <> shown size <> "&title=" <> title number size
                        added <- send (request "POST" (bearerPath owner <> "/add") ["Content-Length: " <> shown (ByteString.length body)] body)
                        page <- send (request "GET" (bearerPath owner) [] "")
                        pure (added, page)

            forM_ (zip3 numbers owners replies) $ \(number, owner, received) ->
                forM_ (zip rounds received) $ \(size, (added, page)) -> do
                    (rawStatus added, header "Location" added) @?= (303, [bearerPath owner <> "?added"])
                    rawStatus page @?= 200
                    titlesIn page @?= [title number n | n <- [1 .. size]]
        , testCase "bearers of one collection see only what their own grant permits" . withCollections $ \_ host -> do
            owner <- newCollection host
            first' <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "First" "https://example.com/1" (day 0)
            second' <- addArticle owner "123e4567-e89b-42d3-a456-426614174003" "Second" "https://example.com/2" (day 0)
            let collection = collectionIdentifier owner
                reader seed scope = addGrant owner seed (Set.singleton ReadArticles) scope later
            -- The first or the last of them arrives last. It reads one article, so a request that gets its rights by mistake fails.
            bearers <- sequence [reader 1 (OneArticle collection first'), pure (ownerToken owner), reader 2 (WholeCollection collection), reader 3 (OneArticle collection second')]
            alone <- mapM (fmap exchangeBody . runApplication (application ignoreMessages host) . pageRequest) bearers
            length (nub alone) @?= length bearers

            together <- withQueueingServer host (length bearers) $ \send ->
                inParallel . flip map bearers $ \bearer ->
                    forM rounds . const $ send (request "GET" (bearerPath bearer) [] "")
            map (map rawBody) together @?= map (replicate (length rounds)) alone
        , testCase "operator messages of requests that fail at once stay whole" . withCollections $ \_ host -> do
            owners <- mapM (const (newCollection host)) numbers
            forM_ owners $ \owner -> corruptArticle owner "123e4567-e89b-42d3-a456-426614174002" (day 0)
            meet <- newBarrier (length owners)

            written <- withPackets $ \handle receive -> do
                let app = application (writeMessage handle) host{hostClock = meet >> hostClock host}
                -- Without a receiver, messages in many packets would fill the socket, and the requests couldn’t finish.
                _ <- forkIO . void . inParallel $ map (statusOf app . pageRequest . ownerToken) owners
                replicateM (length owners) receive

            let message owner = "Collection " <> renderCollectionId (collectionIdentifier owner) <> " has corrupt data.\n"
            sort written @?= sort (map (encodeUtf8 . message) owners)
        , testCase "client and server share one capability" $ getNumCapabilities >>= (@?= 1)
        ]
  where
    numbers = [1 .. 8] :: [Int]
    rounds = [1 .. 3] :: [Int]
    title number size = "Article-" <> shown size <> "-of-" <> shown number
    shown = Char8.pack . show @Int
    titlesIn page = [title number size | number <- numbers, size <- rounds, (title number size <> "</a>") `ByteString.isInfixOf` rawBody page]

{- | Serve a host for requests to one collection, whose operations take turns, and let them alternate.
The first operation of the first request ends only when the given number of requests have arrived and the others wait for their turn, or after two seconds.
-}
withQueueingServer :: CollectionHost -> Int -> ((ByteString -> IO RawResponse) -> IO a) -> IO a
withQueueingServer host parties action = do
    arrived <- newIORef []
    let app received respond = do
            thread <- myThreadId
            atomicModifyIORef' arrived (\threads -> (thread : threads, ()))
            application ignoreMessages host{hostClock = hold thread >> hostClock host} received respond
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

-- | An action that returns as soon as the given number of threads wait in it, or after two seconds, so that a test with fewer requests than expected fails with their responses.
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
        [ testCase "a denied bearer" . withStored $ \host owner -> do
            unknown <- unknownBearer owner
            expired <- addGrant owner 2 (Set.fromList [minBound .. maxBound]) (WholeCollection (collectionIdentifier owner)) (day 0)
            forM_ [ownerToken owner <> ".", wellFormed, unknown, expired] $ \bearer -> allFail host bearer 404 ""
        , testCase "a path or method outside the route table" . withStored $ \host owner ->
            forM_ [("GET", "/"), ("GET", "/unknown"), ("PUT", "/add"), ("POST", ""), ("DELETE", ""), ("POST", "/unknown")] $ \(method, path) ->
                assertSecret host (ownerToken owner) (requestTo "evil.example" method (bearerPath (ownerToken owner) <> path) ("Content-Length: 0" : foreignOrigin) "") (Just 404) ""
        , testCase "no served action is missing here" . withStored $ \host owner -> do
            replies <- forM ["/add", "/edit", "/state", "/link", "/delete", "/delete-collection"] $ \path ->
                (path,) <$> serveLogged host (request "POST" (bearerPath (ownerToken owner) <> path) ["Content-Length: 0"] "")
            [path | (path, (reply, _)) <- replies, fmap rawStatus reply /= Just 404] @?= servedActions
        , testCase "a rejected body" . withStored $ \host owner ->
            forM_ servedActions $ \path -> do
                let rejected headers body = assertSecret host (ownerToken owner) (requestTo "evil.example" "POST" (bearerPath (ownerToken owner) <> path) (headers <> foreignOrigin) body)
                rejected ["Content-Length: " <> Char8.pack (show (bodyLimit + 1))] "" (Just 413) ""
                rejected ["Transfer-Encoding: chunked"] "7\r\ntitle=a\r\n0\r\n\r\n" (Just 411) ""
                rejected ["Content-Length: 21"] "title=%FF&confirm=%FF" (Just 400) ""
                rejected ["Content-Length: 9"] "title=" Nothing ""
        , testCase "a busy collection" . withStored $ \host owner ->
            holdExclusive owner $ allFail host (ownerToken owner) 503 ""
        , testCase "a corrupt collection" . withStored $ \host owner -> do
            damage owner "DELETE FROM collection_meta"
            allFail host (ownerToken owner) 500 (named owner "has corrupt data")
        , testCase "an unavailable collection" . withStored $ \host owner -> do
            damage owner "PRAGMA user_version = 99"
            allFail host (ownerToken owner) 500 (named owner "is unavailable")
        , testCase "a corrupt article, for each request that reads it" . withStored $ \host owner -> do
            damage owner "UPDATE article SET title = ' Stored '"
            forM_ [served | served <- servedRequests, servedStatus served /= 400, (servedPath served, servedStatus served) `notElem` [("/add", 303), ("/delete", 303), ("/link", 200), ("/delete-collection", 303)]] $ \served ->
                fails host (ownerToken owner) served 500 (named owner "has corrupt data")
        , testCase "a collection that can be read but not written" . withStored $ \host owner -> do
            forM_ ((,) <$> ["article", "capability"] <*> ["INSERT", "UPDATE", "DELETE"]) $ \(table, event) ->
                damage owner ("CREATE TRIGGER reject_" <> table <> event <> " BEFORE " <> event <> " ON " <> table <> " BEGIN SELECT RAISE(ABORT, 'rejected'); END")
            forM_ [served | served <- servedRequests, servedMethod served == "POST", servedStatus served < 400] $ \served ->
                fails host (ownerToken owner) served 500 (named owner "is unavailable")
        , testCase "an unexpected exception whose text contains the link" . withStored $ \host owner -> do
            let exception = ErrorCall ("failed for " <> Char8.unpack (bearerPath (ownerToken owner)))
            allFail host{hostClock = throwIO exception} (ownerToken owner) 500 "A request failed with an exception of type ErrorCall.\n"
        , testCase "a request that Warp rejects itself" . withStored $ \host owner -> do
            let rejected rest = assertSecret host (ownerToken owner) ("GET " <> bearerPath (ownerToken owner) <> rest)
            rejected "\r\n\r\n" Nothing ""
            rejected " HTTX/1.1\r\n\r\n" (Just 400) ""
            rejected " HTTP/1.1\r\nHost: localhost\r\n" (Just 400) ""
            rejected (" HTTP/1.1\r\nHost: localhost\r\nGET " <> bearerPath (ownerToken owner) <> " HTTP/1.1\r\n\r\n") (Just 400) ""
            rejected (" HTTP/1.1\r\nHost: localhost\r\nX-Filler: " <> ByteString.replicate (51 * 1024) 97 <> "\r\n\r\n") (Just 400) ""
        , testCase "the start of an HTTP/2 connection" . withStored $ \host owner ->
            assertSecret host (ownerToken owner) "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n" (Just 400) ""
        ]
  where
    servedActions = nub [servedPath served | served <- servedRequests, servedMethod served == "POST"]
    -- Every request that the owner may send fails before its route does anything of its own.
    allFail host bearer status message =
        forM_ [served | served <- servedRequests, servedStatus served < 400] $ \served -> fails host bearer served status message
    fails host bearer served = assertSecret host bearer (servedRequest "evil.example" foreignOrigin bearer served) . Just
    named owner problem = "Collection " <> encodeUtf8 (renderCollectionId (collectionIdentifier owner)) <> " " <> problem <> ".\n"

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
    -- The reply to the owner or to an unknown bearer and the page of a reader afterward, without the bearers, the collection identifier in the bearer of a new link, and the date.
    outcome host headers known served = withStored $ \collections owner -> do
        bearer <- if known then pure (ownerToken owner) else unknownBearer owner
        reader <- addGrant owner 2 (Set.singleton ReadArticles) (WholeCollection (collectionIdentifier owner)) later
        let readerPage = exchangeBody <$> runApplication (application ignoreMessages collections) (pageRequest reader)
            hide = encodeUtf8 . Text.replace (Text.dropWhileEnd (/= '.') reader) "COLLECTION." . Text.replace reader "READER" . Text.replace (ownerToken owner) "OWNER" . decodeUtf8
            comparable reply = reply{rawHeaders = [hide <$> field | field <- rawHeaders reply, fst field /= "Date"], rawBody = hide (rawBody reply)}

        before <- readerPage
        (reply, written) <- serveLogged collections (servedRequest host (headers (encodeUtf8 (ownerToken owner))) bearer served)
        after <- readerPage

        let expected = (Just (if known then servedStatus served else 404), "", known && servedStatus served == 303)
        assertEqual (describe known served) expected (rawStatus <$> reply, written, after /= before)
        mapM_ assertCommonHeaders reply
        pure (comparable <$> reply, hide after)
    describe known served = (if known then "the owner sends " else "an unknown bearer sends ") <> show served

serveTests :: TestTree
serveTests =
    testGroup
        "Serving until a stop"
        [ testCase "serve announces its public origin, writes nothing else, and passes on the handler that finds titles" . withStored $ \host owner -> do
            let accepted = [served | served <- servedRequests, servedStatus served < 400]

            ((port, replies), written) <- capturingStandardError . serving host $ \port stop -> do
                replies <- forM accepted $ exchange port . servedRequest "evil.example" foreignOrigin (ownerToken owner)
                (port, replies) <$ stop

            map rawStatus replies @?= map servedStatus accepted
            mapM_ ((`assertContains` "Title (optional)") . rawBody) (take 1 replies)
            written @?= "Eselsohr listens on 127.0.0.1:" <> Char8.pack (show port) <> " for https://example.org.\n"
        , testCase "serve ends after the transactions of cancelled requests are rolled back" . withStored $ \host owner -> do
            reached <- newEmptyMVar
            let waiting = putMVar reached () >> forever (threadDelay 1000000)
                body = "url=https%3A%2F%2Fexample.com%2Fnew&title=New"

            -- The transaction waits at its clock, and its end takes longer than that of the server would without waiting for it.
            reply <- newEmptyMVar
            (_, written) <- capturingStandardError . serving host{hostClock = waiting `finally` threadDelay 500000} $ \port stop -> do
                _ <- forkFinally (exchangeLate port (bearerPath (ownerToken owner) <> "/add") (ByteString.length body) (pure body)) (putMVar reply)
                takeMVar reached
                stop

            holdExclusive owner (pure ())
            takeMVar reply >>= either throwIO (@?= Nothing)
            length (Char8.lines written) @?= 1
        ]

-- | Serve a host with operator messages on standard error, use its port and an action that stops it, and return once it has ended.
serving :: CollectionHost -> (PortNumber -> IO () -> IO a) -> IO a
serving host use = do
    (port, reserved) <- openFreePort
    close reserved
    origin <- either (assertFailure . show) pure (parsePublicOrigin "https://example.org")
    started <- newEmptyMVar
    stopped <- newEmptyMVar
    ended <- newEmptyMVar
    let config = Config "unused" (PortListener "127.0.0.1" port) origin 5000
        logMessage message = writeMessage stderr message >> void (tryPutMVar started ())
        server = serve (const (pure Nothing)) config host (Just (\_ -> PublicWeb (\_ -> pure Nothing))) logMessage (readMVar stopped)
        within seconds failure action = timeout (seconds * 1000000) action >>= maybe (assertFailure failure) pure

    bracket (forkIOWithUnmask (\unmask -> try @SomeException (unmask server) >>= putMVar ended)) killThread $ \_ -> do
        within 5 "the server did not start within five seconds" (takeMVar started)
        result <- use (fromIntegral port) (putMVar stopped ())
        within 10 "the server did not end within ten seconds" (takeMVar ended) >>= either throwIO pure
        pure result

-- | Headers in which a proxy or a client can name another origin.
foreignOrigin :: [ByteString]
foreignOrigin = ["X-Forwarded-Host: evil.example", "X-Forwarded-Proto: http", "X-Forwarded-Prefix: /evil", "Forwarded: host=evil.example;proto=http"]

-- | A request to a route of a bearer, and the status that the owner receives.
data Served = Served
    { servedMethod :: ByteString
    , servedPath :: ByteString
    , servedBody :: ByteString
    , servedStatus :: Int
    }
    deriving stock (Show)

{- | The requests of an owner to each served route of a bearer, one for each kind of reply.
A request with the status 303 has to change what a reader sees, also after the ones before it, so each edit that succeeds has an article of its own, and the deletions come last.
The tests of links send these requests, and one of them fails if a served action is missing here.
-}
servedRequests :: [Served]
servedRequests =
    [ Served "GET" "" "" 200
    , Served "GET" "?added" "" 200
    , Served "GET" "/add" "" 200
    , Served "GET" "/delete" "" 200
    , Served "GET" "/link" "" 200
    , Served "GET" ("/link?article=" <> encodeUtf8 storedArticle) "" 200
    , Served "GET" "/delete-collection" "" 200
    , Served "POST" "/add" "url=https%3A%2F%2Fexample.com%2Fnew&title=New" 303
    , Served "POST" "/add" "url=https%3A%2F%2Fexample.com%2Fstored&title=New" 409
    , Served "POST" "/add" "url=&title=" 422
    , Served "POST" "/edit" ("edition=" <> encodeUtf8 storedArticle <> ".0&title=New&tags=new") 303
    , Served "POST" "/edit" ("edition=" <> encodeUtf8 storedArticle <> ".0&title=") 422
    , Served "POST" "/edit" ("edition=" <> encodeUtf8 storedArticle <> ".1&tags=new") 409
    , Served "POST" "/edit" ("edition=" <> encodeUtf8 storedArticle <> ".9223372036854775808&tags=new") 400
    , Served "POST" "/state" ("read=" <> encodeUtf8 otherStoredArticle <> ".0") 303
    , Served "POST" "/state" ("read=" <> encodeUtf8 otherStoredArticle <> ".1") 409
    , Served "POST" "/state" ("read=" <> encodeUtf8 otherStoredArticle <> ".9223372036854775808") 400
    , Served "POST" "/link" ("permission=read&scope=" <> encodeUtf8 storedArticle <> "&days=7") 200
    , Served "POST" "/link" "permission=read&scope=123e4567-e89b-42d3-a456-426614174009&days=7" 409
    , Served "POST" "/delete" ("article=" <> encodeUtf8 otherStoredArticle) 303
    , Served "POST" "/delete-collection" "" 422
    , Served "POST" "/delete-collection" "confirm=yes" 303
    ]

servedRequest :: ByteString -> [ByteString] -> Text -> Served -> ByteString
servedRequest host headers bearer served =
    requestTo host (servedMethod served) (bearerPath bearer <> servedPath served) (size : headers) (servedBody served)
  where
    size = "Content-Length: " <> Char8.pack (show (ByteString.length (servedBody served)))

bearerPath :: Text -> ByteString
bearerPath bearer = "/b/" <> encodeUtf8 bearer

-- | A collection with two articles, on a host with a fixed clock and fixed identifiers and secrets for one more article and one more link.
withStored :: (CollectionHost -> Collection -> IO a) -> IO a
withStored use = withCollections $ \_ host -> do
    owner <- newCollection host
    _ <- addArticle owner storedArticle "Stored" "https://example.com/stored" (day 0)
    _ <- addArticle owner otherStoredArticle "Other" "https://example.com/other" (day 0)
    use host{hostClock = pure (day 1), hostRandomBytes = \size -> pure (ByteString.replicate size 1)} owner

storedArticle, otherStoredArticle :: Text
storedArticle = "123e4567-e89b-42d3-a456-426614174002"
otherStoredArticle = "123e4567-e89b-42d3-a456-426614174003"

{- | Send a request that presents the bearer, and check the status of the reply, if there is one, and all that reaches standard error.
The secret of the bearer may appear in neither, and the reply may not name the origin of 'foreignOrigin'.
-}
assertSecret :: CollectionHost -> Text -> ByteString -> Maybe Int -> ByteString -> Assertion
assertSecret host bearer sent status written = do
    (reply, logged) <- serveLogged host sent
    assertEqual (Char8.unpack (ByteString.take 400 sent)) (status, written) (rawStatus <$> reply, logged)
    forM_ reply $ \response -> do
        assertPageHeaders response
        forM_ [secret, "evil.example"] $ \text ->
            assertBool ("the reply contains " <> Char8.unpack text) . not $
                any (text `ByteString.isInfixOf`) (rawBody response : map snd (rawHeaders response))
  where
    secret = encodeUtf8 (Text.splitOn "." bearer !! 2)

-- | A bearer that parses but names no existing collection.
wellFormed :: Text
wellFormed = "v2.Ej5FZ-ibQtOkVkJmFBdAAA.AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8"

-- | A path segment that looks like a bearer but isn’t one.
bearerShaped :: ByteString
bearerShaped = "v2.AAAAAAAAAAAAAAAAAAAAAA.secretsecretsecretsecretsecretsecretsecr"

withServer :: ((ByteString -> IO RawResponse) -> IO a) -> IO a
withServer action = withCollections $ \_ host -> serveHost host action

serveHost :: CollectionHost -> ((ByteString -> IO RawResponse) -> IO a) -> IO a
serveHost = serveApplication . application ignoreMessages

serveApplication :: Application -> ((ByteString -> IO RawResponse) -> IO a) -> IO a
serveApplication app action =
    testWithApplicationSettings (serverSettings ignoreMessages defaultSettings) (pure app) $ \port ->
        action (exchange (fromIntegral port))

{- | Serve one connection with the operator messages on standard error, as in production, and return the reply, if there is one, and all that reaches standard error.
Warp calls its exception hook after the reply and in some cases after it closed the connection, so the result is complete once the thread of the connection has ended.
An exception that ends this thread fails the test, since GHC would print its text.
-}
serveLogged :: CollectionHost -> ByteString -> IO (Maybe RawResponse, ByteString)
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

assertPageHeaders :: RawResponse -> Assertion
assertPageHeaders response = do
    assertCommonHeaders response
    header "Content-Type" response @?= ["text/html; charset=utf-8"]

-- | The security headers that every reply carries, and no cookie.
assertCommonHeaders :: RawResponse -> Assertion
assertCommonHeaders response = do
    mapM_ (\(name, value) -> (name, header name response) @?= (name, [value])) securityHeaders
    header "Set-Cookie" response @?= []
