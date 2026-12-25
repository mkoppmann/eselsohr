{- |
Module      : ServerTests
Description : HTTP tests of the application and the Warp settings

Most tests start the application under Warp on an ephemeral port for the duration of the test and talk to it with raw requests; the body limit and the bearer boundary are also checked by calling the application directly.
Each test serves its own empty temporary collections directory.
The tests check the security headers on page, error, and Warp-generated responses, HEAD without a body, the declared body length and its limit, that presented text on bearer routes creates no file, and that operator messages never contain request data.
Warp closes the connection without a reply when it cannot split the request line, so that case is checked for the absence of a reply and of a log.
Client and server run in the same process, whose single capability is checked here because "Suite" relies on it.
-}
module ServerTests (serverTests) where

import Control.Concurrent (forkIOWithUnmask, getNumCapabilities, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (ErrorCall (..), finally, throwIO)
import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Eselsohr.Config (Listener (..))
import Eselsohr.Store.Runtime (CollectionDirectory)
import Eselsohr.Web.Server
import Network.Socket (PortNumber)
import Network.Wai (Application, Request, RequestBodyLength (..), defaultRequest, pathInfo, requestBodyLength, requestMethod, setRequestBodyChunks)
import Network.Wai.Handler.Warp (setFork, testWithApplicationSettings, withApplicationSettings)
import RawHttp
import System.Directory (listDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, arbitrary, choose, elements, forAll, ioProperty, oneof, testProperty, vectorOf, (.&&.), (===))
import WebFixtures (capturingMessages, exchangeStatus, ignoreMessages, runApplication, withCollections)

serverTests :: TestTree
serverTests = testGroup "Server" [pageTests, limitTests, boundaryTests, warpTests]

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
        , testCase "a declared body at the limit is routed, one byte more is not" . withCollections $ \_ directory -> do
            statusOf (application ignoreMessages directory) (declaring bodyLimit) >>= (@?= 200)
            statusOf (application ignoreMessages directory) (declaring (bodyLimit + 1)) >>= (@?= 413)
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
        readDeclaredBody declared (setRequestBodyChunks next defaultRequest)

boundaryTests :: TestTree
boundaryTests =
    testGroup
        "Bearer boundary"
        [ testProperty "presented text on bearer routes gets the invalid-link page and creates no file" . forAll presentedText $ \presented ->
            ioProperty . withCollections $ \path directory -> do
                statuses <- mapM (statusOf (application ignoreMessages directory)) (bearerRequests presented)
                files <- listDirectory path
                pure (statuses === [404, 404] .&&. files === [])
        , testCase "a well-formed bearer for an unknown collection creates no file" . withCollections $ \path directory -> do
            statuses <- mapM (statusOf (application ignoreMessages directory)) (bearerRequests wellFormed)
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
withServer action = withCollections $ \_ directory ->
    testWithApplicationSettings (serverSettings loopback ignoreMessages) (pure (application ignoreMessages directory)) $ \port ->
        action (exchange (fromIntegral port))

{- | Serve one connection without rethrowing application exceptions, so Warp's hooks handle them, and capture operator messages.
Warp calls its exception hook after the reply and in some cases after it closed the connection, so the messages are read once the thread of the connection has ended.
-}
serveLogged :: ((Text -> IO ()) -> CollectionDirectory -> Application) -> (PortNumber -> IO a) -> IO (a, [Text])
serveLogged app action = withCollections $ \_ directory -> do
    (logMessage, logged) <- capturingMessages
    ended <- newEmptyMVar
    let settings =
            setFork
                (\connection -> void $ forkIOWithUnmask (\unmask -> connection unmask `finally` putMVar ended ()))
                (serverSettings loopback logMessage)

    withApplicationSettings settings (pure (app logMessage directory)) $ \port -> do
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
