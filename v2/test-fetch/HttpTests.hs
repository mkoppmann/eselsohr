{- |
Module      : HttpTests
Description : Tests of requests and their redirects

'httpTests' request pages with 'withPage' from websites of "Websites", which record the requests they receive.
All of them run while the environment names proxies, which "Main" sets.
-}
module HttpTests (httpTests) where

import Certificates
import Control.Concurrent (threadDelay)
import Control.Exception (ErrorCall (..), throwIO, try)
import Control.Monad (forever, unless)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_, traverse_)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.X509 (AltName (..))
import Eselsohr.Fetch.Address (Address (..), AnswerRefusal (..))
import Eselsohr.Fetch.Connect
import Eselsohr.Fetch.Http
import Eselsohr.Fetch.Network
import Eselsohr.Fetch.Visit (VisitRefusal (..), parseOwnHost)
import Eselsohr.WebUrl (parseWebUrl)
import Network.HTTP.Client (BodyReader, Response, brConsume, responseBody, responseStatus)
import Network.HTTP.Types.Status (statusCode)
import System.Environment (lookupEnv)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Websites

httpTests :: TestTree
httpTests =
    testGroup
        "Requests"
        [ testGroup
            "Content"
            [ testCase "a request consists of these lines, also with proxies in the environment" $
                withPages (const page) $ \port requests -> do
                    lookupEnv "http_proxy" >>= (@?= Just "http://9.9.9.10:3128")
                    fetched <- fetch (internet names port) "http://site.example/a/b?c=d&e#f"
                    fetched @?= Right 200
                    requests >>= (@?= [requestFor "site.example" "/a/b?c=d&e"])
            , testCase "a redirect adds neither a cookie nor the previous URL to the next request" $
                withPages (pages [("/start", redirect 302 "Set-Cookie: secret=1\r\nLocation: http://other.example/"), ("/", page)]) $ \port requests -> do
                    fetched <- fetch (internet names port) "http://site.example/start"
                    fetched @?= Right 200
                    requests >>= (@?= [requestFor "site.example" "/start", requestFor "other.example" "/"])
            , testCase "a request over TLS has the same lines" $ do
                withTlsPages (websiteCertificate [AltNameDNS "site.example"]) (const page) $ \port requests -> do
                    fetched <- fetch (internet names port) "https://site.example/"
                    fetched @?= Right 200
                    requests >>= (@?= [requestFor "site.example" "/"])
            ]
        , testGroup
            "Redirects"
            [ testCase "these statuses redirect if there is a location" $
                for_ ([(status, 200) | status <- [301, 302, 303, 307, 308]] <> [(status, status) | status <- [200, 201, 300, 304, 305, 306, 404]]) $ \(status, expected) ->
                    withPages (pages [("/start", redirect status "location: /"), ("/", page)]) $ \port _ -> do
                        fetched <- fetch (internet names port) "http://site.example/start"
                        (status, fetched) @?= (status, Right expected)
            , testCase "a redirect without a location is the last response" $
                withPages (const (redirect 302 "Server: example")) $ \port _ -> do
                    fetched <- fetch (internet names port) "http://site.example/"
                    fetched @?= Right 302
            , testCase "a relative location belongs to the URL that answered with it" $ do
                let moves =
                        [ ("/start", redirect 302 "Location: http://other.example/a/b")
                        , ("/a/b", redirect 302 "Location: c?d")
                        , ("/a/c?d", redirect 302 "Location: ../e")
                        , ("/e", page)
                        ]
                withPages (pages moves) $ \port requests -> do
                    fetched <- fetch (internet names port) "http://site.example/start"
                    fetched @?= Right 200
                    requests >>= (@?= requestFor "site.example" "/start" : map (requestFor "other.example") ["/a/b", "/a/c?d", "/e"])
            , testCase "five redirects are followed, but not six" $
                for_ [("http://site.example/5", Right 200), ("http://site.example/6", Left (NotVisited TooManyRedirects))] $ \(url, expected) -> do
                    let moves = [("/" <> number, redirect 302 ("Location: " <> next)) | (number, next) <- [("6", "5"), ("5", "4"), ("4", "3"), ("3", "2"), ("2", "1"), ("1", "0")]]
                    withPages (pages (("/0", page) : moves)) $ \port requests -> do
                        fetched <- fetch (internet names port) url
                        (url, fetched) @?= (url, expected)
                        requests >>= (@?= 6) . length
            , testCase "the connection to a site that redirects is closed before the next one is opened" $ do
                -- The website only serves the next connection after the end of the previous one.
                let redirecting receive send = receive >> traverse_ send (redirect 302 "Location: /") >> untilEnd receive
                    untilEnd receive = receive >>= \received -> unless (Char8.null received) (untilEnd receive)
                withListener (unencrypted redirecting) $ \port -> do
                    fetched <- timeout 5000000 (fetch (internet names port) "http://site.example/")
                    fetched @?= Just (Left (NotVisited TooManyRedirects))
            , testCase "a redirect leads from HTTPS to HTTP and back" $
                withTlsPages (websiteCertificate [AltNameDNS "site.example"]) (pages [("/start", redirect 302 "Location: http://site.example/plain"), ("/", page)]) $ \securePort _ ->
                    withPages (const (redirect 302 "Location: https://site.example/")) $ \plainPort _ -> do
                        let network = internet names plainPort
                            open address port = openConnection (if port == 443 then internet names securePort else network) address port
                        (recorder, attempts) <- recording network{openConnection = open}
                        fetched <- fetch recorder "https://site.example/start"
                        fetched @?= Right 200
                        attempts >>= (@?= [(website, 443), (website, 80), (website, 443)])
            ]
        , testGroup
            "Refused redirects"
            [ testCase "a redirect to an address that isn’t public leads to no connection"
                $ for_ ["http://127.0.0.1/", "https://[::1]/", "http://private.example/", "//private.example/", "http://mixed.example/", "http://eselsohr-address.example/"]
                $ redirected (NotConnected (Refused NotPublic))
            , testCase "a redirect to Eselsohr itself leads to no connection"
                $ for_ ["http://eselsohr.example/", "https://eselsohr.example/", "//ESELSOHR.example./"]
                $ redirected (NotVisited LeadsToOwnHost)
            , testCase "a redirect to something else than a website leads to no connection"
                $ for_ ["ftp://site.example/", "file:///etc/passwd", "gopher://site.example/", "http://site.example:81/", "http://user@site.example/", "http:///", "\xff"]
                $ redirected (NotVisited InvalidRedirect)
            , testCase "a redirect to an unknown host fails" $
                redirected (NotConnected UnknownHost) "http://unknown.example/"
            , testCase "the host is resolved and checked again for each request" $
                withPages (const (redirect 302 "Location: /")) $ \port _ -> do
                    lookups <- newIORef (0 :: Int)
                    let changing host
                            | host == "site.example" = do
                                earlier <- atomicModifyIORef' lookups (\number -> (number + 1, number))
                                pure [if earlier == 0 then website else IPv4 127 0 0 1]
                            | otherwise = resolveHost (internet names port) host
                    (network, attempts) <- recording (internet names port){resolveHost = changing}
                    fetched <- fetch network "http://site.example/"
                    fetched @?= Left (NotConnected (Refused NotPublic))
                    attempts >>= (@?= [(website, 80)])
            ]
        , testGroup
            "Limits before the body"
            [ testCase "100 headers are accepted, but not 101" $
                for_ [(100, Right 200), (101, Left InvalidResponse)] $ \(number, expected) ->
                    answered expected ["HTTP/1.1 200 OK\r\n", Char8.concat (replicate number "A: b\r\n"), "\r\n"]
            , testCase "a header of 16 KiB is accepted, but not one that is more than a chunk longer" $
                for_ [(16384, Right 200), (16384 + chunk + 1, Left InvalidResponse)] $ \(size, expected) ->
                    answered expected ["HTTP/1.1 200 OK\r\n", headerOf size, "\r\n"]
            , testCase "64 KiB before the body are accepted, but not a chunk more" $
                for_ [(65536, Right 200), (65536 + chunk, Left InvalidResponse)] $ \(size, expected) -> do
                    -- The first and the last line have 19 bytes.
                    let (number, rest) = (size - 19) `divMod` 16000
                        response = ["HTTP/1.1 200 OK\r\n"] <> replicate number (headerOf 16000) <> [headerOf rest, "\r\n"]
                    sum (map Char8.length response) @?= size
                    answered expected response
            , testCase "the records of TLS count too" $
                for_ [(pure, Right 200), (map Char8.singleton . Char8.unpack, Left InvalidResponse)] $ \(split, expected) ->
                    withTlsPages (websiteCertificate [AltNameDNS "site.example"]) (const (split ("HTTP/1.1 200 OK\r\n" <> headerOf 8000 <> "\r\n"))) $ \port _ -> do
                        fetched <- fetch (internet names port) "https://site.example/"
                        fetched @?= expected
            , testCase "the body doesn’t count" $
                withPages (const ["HTTP/1.1 200 OK\r\n\r\n", Char8.replicate 400000 'b']) $ \port _ -> do
                    fetched <- fetchWith (fmap Char8.concat . brConsume . responseBody) (internet names port) "http://site.example/"
                    Char8.length <$> fetched @?= Right 400000
            , testCase "a body arrives as the website sent it, also if it is called compressed" $
                withPages (const ["HTTP/1.1 200 OK\r\nContent-Encoding: gzip\r\n\r\n", "body"]) $ \port _ -> do
                    fetched <- fetchWith (fmap Char8.concat . brConsume . responseBody) (internet names port) "http://site.example/"
                    fetched @?= Right "body"
            , testCase "a website that never gets to its response is refused" $
                for_ [("", "HTTP/1.1 100 Continue\r\n\r\n"), ("", "HTTP/1.1 103 Early Hints\r\nLink: </style.css>\r\n\r\n"), ("HTTP/1.1 200 OK\r\n", "not a header\r\n"), ("HTTP/1.1 200 OK\r\n", "x")] $ \(start, endless) ->
                    answered (Left InvalidResponse) (start : repeat (Char8.concat (replicate 100 endless)))
            , testCase "an early hint before the response is accepted" $
                answered (Right 200) ["HTTP/1.1 103 Early Hints\r\nLink: </style.css>\r\n\r\n", "HTTP/1.1 200 OK\r\n\r\n"]
            ]
        , testGroup
            "Failures"
            [ testCase "something else than a complete HTTP response is refused"
                $ for_ [[], ["HTTP/1.1 200 OK\r\nA: b\r\n"], ["HTTP/1.1 200"], ["SSH-2.0-OpenSSH\r\n"], ["<html>\r\n\r\n"], ["HTTP/1.1 2oo OK\r\n\r\n"]]
                $ answered (Left InvalidResponse)
            , testCase "a website that doesn’t answer can be left, and all connections are closed" $ do
                before <- openDescriptors
                withListener (const (forever (threadDelay 1000000))) $ \port -> do
                    fetched <- timeout 100000 (fetch (internet names port) "http://site.example/")
                    fetched @?= Nothing
                withPages (pages [("/start", redirect 302 "Location: /"), ("/", page)]) $ \port _ -> do
                    failed <- try (fetchWith (const (throwIO (ErrorCall "failed"))) (internet names port) "http://site.example/start")
                    failed @?= (Left (ErrorCall "failed") :: Either ErrorCall (Either PageFailure ()))
                openDescriptors >>= (@?= before)
            ]
        ]

-- | Check what happens to a fetch whose first response is this one.
answered :: Either PageFailure Int -> [ByteString] -> Assertion
answered expected response =
    withPages (const response) $ \port _ -> do
        fetched <- fetch (internet names port) "http://site.example/"
        (take 2 response, fetched) @?= (take 2 response, expected)

-- | Check that a fetch fails after a redirect to this location, and that nothing except the website is connected to.
redirected :: PageFailure -> ByteString -> Assertion
redirected expected location =
    withPages (const (redirect 302 ("Location: " <> location))) $ \port _ -> do
        (network, attempts) <- recording (internet names port)
        fetched <- fetch network "http://site.example/"
        (location, fetched) @?= (location, Left expected)
        attempts >>= (@?= [(website, 80)])

-- | The status of the last response.
fetch :: Network -> Text -> IO (Either PageFailure Int)
fetch = fetchWith (pure . statusCode . responseStatus)

-- | Fetch a page at a time when the certificates are valid.
fetchWith :: (Response BodyReader -> IO a) -> Network -> Text -> IO (Either PageFailure a)
fetchWith use network url = do
    connector <- newConnector network authority (pure issued)
    withPage connector (valid (parseOwnHost "eselsohr.example")) (valid (parseWebUrl url)) use
  where
    valid :: (Show err) => Either err a -> a
    valid = either (error . show) id

requestFor :: ByteString -> ByteString -> ByteString
requestFor host target =
    Char8.intercalate
        "\r\n"
        [ "GET " <> target <> " HTTP/1.1"
        , "Host: " <> host
        , "User-Agent: Eselsohr"
        , "Accept: text/html, application/xhtml+xml"
        , "Accept-Encoding: identity"
        , "Connection: close"
        , ""
        , ""
        ]

-- | Choose the response by the target of the request.
pages :: [(ByteString, [ByteString])] -> ByteString -> [ByteString]
pages responses request = fromMaybe ["HTTP/1.1 404 Not Found\r\n\r\n"] $ do
    [_, target, _] <- Char8.words . fst <$> Just (Char8.break (== '\r') request)
    lookup target responses

page :: [ByteString]
page = ["HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n"]

-- | A response with this status and these header lines.
redirect :: Int -> ByteString -> [ByteString]
redirect status headers = ["HTTP/1.1 " <> Char8.pack (show status) <> " Moved\r\n" <> headers <> "\r\n\r\n"]

-- | A header line of this size.
headerOf :: Int -> ByteString
headerOf size = "A: " <> Char8.replicate (size - 5) 'b' <> "\r\n"

-- | The most bytes that the handler receives at once without TLS, by which a response can exceed a limit.
chunk :: Int
chunk = 8192

names :: [(Text, [Address])]
names =
    [ ("site.example", [website])
    , ("other.example", [IPv4 9 9 9 10])
    , ("private.example", [IPv4 192 168 0 1])
    , ("mixed.example", [website, IPv4 10 0 0 1])
    , ("127.0.0.1", [IPv4 127 0 0 1])
    , ("[::1]", [IPv6 0 0 0 0 0 0 0 1])
    , ("eselsohr.example", [IPv4 1 1 1 1])
    , ("eselsohr-address.example", [IPv4 1 1 1 1])
    ]

website :: Address
website = IPv4 9 9 9 9
