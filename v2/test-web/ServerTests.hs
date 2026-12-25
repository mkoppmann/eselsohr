{- |
Module      : ServerTests
Description : HTTP tests of the application and the Warp settings

Most tests start the application under Warp on an ephemeral port for the duration of the test and talk to it with raw requests; the body limit, the bearer boundary, and the operator messages of parallel requests are also checked by calling the application directly.
Each test serves its own empty temporary collections directory.
The tests check the security headers on page, error, and Warp-generated responses, HEAD without a body, the declared body length and its limit, that presented text on bearer routes creates no file, and that operator messages never contain request data.
Warp closes the connection without a reply when it cannot split the request line, so that case is checked for the absence of a reply and of a log.
The tests of parallel requests present several bearers at once, for separate collections and for the same one, and hold the requests at the clock until all of them are inside a transaction.
One of them makes these requests fail and checks that each operator message is written at once, since parts could mix with those of another request.
Client and server run in the same process, whose single capability is checked here because "Suite" relies on it.
-}
module ServerTests (serverTests) where

import Bluefin.IO (effIO, runEff)
import Control.Concurrent (forkFinally, forkIO, forkIOWithUnmask, getNumCapabilities, modifyMVar, newEmptyMVar, newMVar, putMVar, takeMVar)
import Control.Exception (ErrorCall (..), bracket, finally, throwIO)
import Control.Monad (forM, forM_, join, replicateM, void, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (nub, sort)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime (..), fromGregorian)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Config (Listener (..))
import Eselsohr.Id (renderCollectionId)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Web.Answer (bodyLimit, readDeclaredBody)
import Eselsohr.Web.Server
import Network.Socket (Family (..), PortNumber, SocketType (..), close, defaultProtocol, socketPair, socketToHandle)
import Network.Socket.ByteString (recv)
import Network.Wai (Application, Request, RequestBodyLength (..), defaultRequest, pathInfo, requestBodyLength, requestMethod)
import Network.Wai.Handler.Warp (setFork, testWithApplicationSettings, withApplicationSettings)
import RawHttp
import System.Directory (listDirectory)
import System.IO (Handle, IOMode (..), hClose)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, arbitrary, choose, elements, forAll, ioProperty, oneof, testProperty, vectorOf, (.&&.), (===))
import WebFixtures

serverTests :: TestTree
serverTests = testGroup "Server" [pageTests, limitTests, boundaryTests, parallelTests, warpTests]

pageTests :: TestTree
pageTests =
    testGroup
        "Pages"
        [ testCase "the deletion notice" . withServer $ \send -> do
            response <- send (request "GET" "/deleted" [] "")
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

            replies <- withMeetingServer host (length owners) $ \send ->
                inParallel . flip map (zip numbers owners) $ \(number, owner) ->
                    forM rounds $ \size -> do
                        let body = "url=https%3A%2F%2Fexample.com%2F" <> shown size <> "&title=" <> title number size
                        added <- send (request "POST" (path owner <> "/add") ["Content-Length: " <> shown (ByteString.length body)] body)
                        page <- send (request "GET" (path owner) [] "")
                        pure (added, page)

            forM_ (zip3 numbers owners replies) $ \(number, owner, received) ->
                forM_ (zip rounds received) $ \(size, (added, page)) -> do
                    (rawStatus added, header "Location" added) @?= (303, [path owner <> "?added"])
                    rawStatus page @?= 200
                    titlesIn page @?= [title number n | n <- [1 .. size]]
        , testCase "bearers of one collection see only what their own grant permits" . withCollections $ \_ host -> do
            owner <- newCollection host
            first' <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "First" "https://example.com/1" created
            second' <- addArticle owner "123e4567-e89b-42d3-a456-426614174003" "Second" "https://example.com/2" created
            let collection = collectionIdentifier owner
                scopes = [OneArticle collection first', OneArticle collection second', WholeCollection collection]
            readers <- forM (zip [1 ..] scopes) $ \(seed, scope) -> addGrant owner seed (Set.singleton ReadArticles) scope later

            let bearers = ownerToken owner : readers
            alone <- mapM (fmap exchangeBody . runApplication (application ignoreMessages host) . pageRequest) bearers
            length (nub alone) @?= length bearers

            together <- withMeetingServer host (length bearers) $ \send ->
                inParallel . flip map bearers $ \bearer ->
                    forM rounds . const $ send (request "GET" (path bearer) [] "")
            map (map rawBody) together @?= map (replicate (length rounds)) alone
        , testCase "operator messages of requests that fail at once stay whole" . withCollections $ \_ host -> do
            owners <- mapM (const (newCollection host)) numbers
            forM_ owners $ \owner -> corruptArticle owner "123e4567-e89b-42d3-a456-426614174002" created
            meet <- newBarrier (length owners)

            written <- withPackets $ \handle receive -> do
                let app = application (writeMessage handle) host{hostClock = meet >> hostClock host}
                -- Without a receiver, messages in many packets would fill the socket, and the requests couldn’t finish.
                _ <- forkIO . void . inParallel $ map (statusOf app . pageRequest . ownerToken) owners
                replicateM (length owners) receive

            let message owner = "Collection " <> renderCollectionId (collectionIdentifier owner) <> " has corrupt data.\n"
            sort written @?= sort (map (encodeUtf8 . message) owners)
        ]
  where
    numbers = [1 .. 8] :: [Int]
    rounds = [1 .. 3] :: [Int]
    path bearer = "/b/" <> encodeUtf8 bearer
    title number size = "Article-" <> shown size <> "-of-" <> shown number
    shown = Char8.pack . show @Int
    titlesIn page = [title number size | number <- numbers, size <- rounds, (title number size <> "</a>") `ByteString.isInfixOf` rawBody page]
    created = UTCTime (fromGregorian 2026 1 1) 0
    later = UTCTime (fromGregorian 2100 1 1) 0

-- | Serve a host whose clock holds each request until the given number of requests wait for it.
withMeetingServer :: CollectionHost -> Int -> ((ByteString -> IO RawResponse) -> IO a) -> IO a
withMeetingServer host parties action = do
    meet <- newBarrier parties
    serveHost host{hostClock = meet >> hostClock host} action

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

warpTests :: TestTree
warpTests =
    testGroup
        "Warp"
        [ testCase "an unsplittable request line is closed without a reply or a log" $ do
            (reply, messages) <- serveLogged application $ \port ->
                exchangeBytes port ("GET /b/" <> bearerShaped <> "\r\n\r\n")
            reply @?= ""
            messages @?= []
        , testCase "an oversized header block gets a 400 with the headers and no log" $ do
            (response, messages) <- serveLogged application $ \port ->
                exchange port (request "GET" ("/b/" <> bearerShaped) ["X-Filler: " <> ByteString.replicate (51 * 1024) 97] "")
            rawStatus response @?= 400
            assertPageHeaders response
            messages @?= []
        , testCase "an uncaught exception gets a 500 with the headers and a type-only log" $ do
            (response, messages) <- serveLogged (\_ _ -> failing) $ \port ->
                exchange port (request "GET" ("/b/" <> bearerShaped) [] "")
            rawStatus response @?= 500
            assertPageHeaders response
            messages @?= ["A request failed with an exception of type ErrorCall."]
            assertNoBearer messages
        , testCase "client and server share one capability" $ getNumCapabilities >>= (@?= 1)
        ]
  where
    failing :: Application
    failing _ _ = throwIO (ErrorCall ("failed for /b/" <> Char8.unpack bearerShaped))

-- | A bearer that parses but names no existing collection.
wellFormed :: Text
wellFormed = "v2.Ej5FZ-ibQtOkVkJmFBdAAA.AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8"

-- | A path segment in the bearer format, which must never reach a log.
bearerShaped :: ByteString
bearerShaped = "v2.AAAAAAAAAAAAAAAAAAAAAA.secretsecretsecretsecretsecretsecretsecr"

withServer :: ((ByteString -> IO RawResponse) -> IO a) -> IO a
withServer action = withCollections $ \_ host -> serveHost host action

serveHost :: CollectionHost -> ((ByteString -> IO RawResponse) -> IO a) -> IO a
serveHost host action =
    testWithApplicationSettings (serverSettings loopback ignoreMessages) (pure (application ignoreMessages host)) $ \port ->
        action (exchange (fromIntegral port))

{- | Serve one connection without rethrowing application exceptions, so Warp's hooks handle them, and capture operator messages.
Warp calls its exception hook after the reply and in some cases after it closed the connection, so the messages are read once the thread of the connection has ended.
-}
serveLogged :: ((Text -> IO ()) -> CollectionHost -> Application) -> (PortNumber -> IO a) -> IO (a, [Text])
serveLogged app action = withCollections $ \_ host -> do
    (logMessage, logged) <- capturingMessages
    ended <- newEmptyMVar
    let settings =
            setFork
                (\connection -> void $ forkIOWithUnmask (\unmask -> connection unmask `finally` putMVar ended ()))
                (serverSettings loopback logMessage)

    withApplicationSettings settings (pure (app logMessage host)) $ \port -> do
        result <- action (fromIntegral port)
        timeout 5000000 (takeMVar ended) >>= maybe (assertFailure "the connection did not end within five seconds") pure
        messages <- logged
        pure (result, messages)

loopback :: Listener
loopback = Listener "127.0.0.1" 0

assertPageHeaders :: RawResponse -> Assertion
assertPageHeaders response = do
    mapM_ (\(name, value) -> (name, header name response) @?= (name, [value])) securityHeaders
    header "Content-Type" response @?= ["text/html; charset=utf-8"]
    header "Set-Cookie" response @?= []

assertNoBearer :: [Text] -> Assertion
assertNoBearer messages =
    assertBool "a message contains the bearer" . not $
        any (Text.isInfixOf "secretsecret") messages
