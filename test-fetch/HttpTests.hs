{- |
Module      : HttpTests
Description : Tests of requests, their redirects, and the title of a page

All tests run while the environment names proxies, which "Main" sets.
-}
module HttpTests (httpTests) where

import Assertions (valid)
import Bluefin.IO (runEff)
import Certificates
import Control.Concurrent (newEmptyMVar, putMVar, readMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (forConcurrently, replicateConcurrently_, wait, withAsync)
import Control.Exception (evaluate)
import Control.Monad (replicateM, replicateM_, unless)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_, traverse_)
import Data.Text (Text)
import Data.Traversable (for)
import Data.X509 (AltName (..))
import Eselsohr.Article (renderTitle)
import Eselsohr.Fetch (fetchTitle)
import Eselsohr.Fetch.Address (Address (..), AnswerRefusal (..), publicAddress)
import Eselsohr.Fetch.Connect
import Eselsohr.Fetch.Http
import Eselsohr.Fetch.Network
import Eselsohr.Fetch.Visit (VisitRefusal (..))
import Eselsohr.WebUrl (parseWebUrl)
import GHC.Clock (getMonotonicTime)
import GHC.Conc.Sync (ThreadStatus (..), listThreads, threadStatus)
import Numeric (showHex)
import System.Environment (lookupEnv)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))
import Websites

httpTests :: TestTree
httpTests = testGroup "Requests" [requestTests, redirectTests, refusedRedirectTests, headerLimitTests, pageTests, bodyLimitTests, memoryTests, titleTests, timeTests, placeTests]

requestTests :: TestTree
requestTests =
    testGroup
        "Content"
        [ testCase "a request consists of these lines, also with proxies in the environment" $
            withPages (const page) $ \port requests -> do
                lookupEnv "http_proxy" >>= (@?= Just "http://9.9.9.10:3128")
                fetched <- fetch (internet port) "http://site.example/a/b?c=d&e#f"
                fetched @?= Right content
                requests >>= (@?= [requestFor "site.example" "/a/b?c=d&e"])
        , testCase "a redirect adds neither a cookie nor the previous URL to the next request" $
            withPages (pages [("/start", redirect 302 "Set-Cookie: secret=1\r\nLocation: http://other.example/"), ("/", page)]) $ \port requests -> do
                fetched <- fetch (internet port) "http://site.example/start"
                fetched @?= Right content
                requests >>= (@?= [requestFor "site.example" "/start", requestFor "other.example" "/"])
        , testCase "a request over TLS has the same lines" $ do
            withTlsPages siteCertificate (const page) $ \port requests -> do
                fetched <- fetch (internet port) "https://site.example/"
                fetched @?= Right content
                requests >>= (@?= [requestFor "site.example" "/"])
        ]

redirectTests :: TestTree
redirectTests =
    testGroup
        "Redirects"
        [ testCase "these statuses redirect if there is a location" $
            for_ (map (,Right content) [301, 302, 303, 307, 308] <> [(200, Right "")] <> map (,Left NoPage) [201, 300, 304, 305, 306, 404]) $ \(status, expected) ->
                withPages (pages [("/start", redirect status "Content-Type: text/html\r\nlocation: /"), ("/", page)]) $ \port _ -> do
                    fetched <- fetch (internet port) "http://site.example/start"
                    (status, fetched) @?= (status, expected)
        , testCase "a redirect without a location is the last response" $
            answered (Left NoPage) (redirect 302 html)
        , testCase "a relative location belongs to the URL that answered with it" $ do
            let moves =
                    [ ("/start", redirect 302 "Location: http://other.example/a/b")
                    , ("/a/b", redirect 302 "Location: c?d")
                    , ("/a/c?d", redirect 302 "Location: ../e")
                    , ("/e", page)
                    ]
            withPages (pages moves) $ \port requests -> do
                fetched <- fetch (internet port) "http://site.example/start"
                fetched @?= Right content
                requests >>= (@?= requestFor "site.example" "/start" : map (requestFor "other.example") ["/a/b", "/a/c?d", "/e"])
        , testCase "the connection to a site that redirects is closed before the next one is opened" $ do
            -- The website only serves the next connection after the end of the previous one.
            let redirecting receive send = receive >> traverse_ send (redirect 302 "Location: /") >> untilEnd receive
                untilEnd receive = receive >>= \received -> unless (Char8.null received) (untilEnd receive)
            withListener (unencrypted redirecting) $ \port -> do
                fetched <- timeout 5000000 (fetch (internet port) "http://site.example/")
                fetched @?= Just (Left (NotVisited TooManyRedirects))
        , testCase "a redirect leads from HTTPS to HTTP and back" $
            withTlsPages siteCertificate (pages [("/start", redirect 302 "Location: http://site.example/plain"), ("/", page)]) $ \securePort _ ->
                withPages (const (redirect 302 "Location: https://site.example/")) $ \plainPort _ -> do
                    let open address port = openConnection (internet (if port == 443 then securePort else plainPort)) address port
                    (network, attempts) <- recording unconnected{openConnection = open}
                    fetched <- fetch network "https://site.example/start"
                    fetched @?= Right content
                    attempts >>= (@?= [(website, 443), (website, 80), (website, 443)])
        ]

refusedRedirectTests :: TestTree
refusedRedirectTests =
    testGroup
        "Refused redirects"
        [ testCase "a redirect that may not be followed leads to no connection"
            $ for_
                [ ("http://127.0.0.1/", NotConnected (Refused NotPublic))
                , ("//private.example/", NotConnected (Refused NotPublic))
                , ("//mixed.example/", NotConnected (Refused NotPublic))
                , ("//proxy.example/", NotConnected (Refused NotPublic))
                , ("https://eselsohr.example/", NotVisited LeadsToOwnHost)
                , ("ftp://site.example/", NotVisited InvalidRedirect)
                , ("http://unknown.example/", NotConnected UnknownHost)
                ]
            $ \(location, expected) ->
                withPages (const (redirect 302 ("Location: " <> location))) $ \port _ -> do
                    (network, attempts) <- recording (internet port)
                    fetched <- fetch network "http://site.example/"
                    (location, fetched) @?= (location, Left expected)
                    attempts >>= (@?= [(website, 80)])
        , testCase "the host is resolved and checked again for each request" $
            withPages (const (redirect 302 "Location: /")) $ \port _ -> do
                (record, lookups) <- collecting
                let changing host = do
                        earlier <- lookups
                        record host
                        if host == "site.example" && host `elem` earlier then pure [IPv4 127 0 0 1] else resolveHost (internet port) host
                (network, attempts) <- recording (internet port){resolveHost = changing}
                fetched <- fetch network "http://site.example/"
                fetched @?= Left (NotConnected (Refused NotPublic))
                attempts >>= (@?= [(website, 80)])
        ]

headerLimitTests :: TestTree
headerLimitTests =
    testGroup
        "Limits before the body"
        [ testCase "100 headers are accepted, but not 101" $
            for_ [(100, headersRead), (101, Left InvalidResponse)] $ \(number, expected) ->
                answered expected ["HTTP/1.1 200 OK\r\n", Char8.concat (replicate number "A: b\r\n"), "\r\n"]
        , testCase "a header of 16 KiB is accepted, but not one that is more than a chunk longer" $
            for_ [(16384, headersRead), (16384 + chunk + 1, Left InvalidResponse)] $ \(size, expected) ->
                answered expected ["HTTP/1.1 200 OK\r\n", headerOf size, "\r\n"]
        , testCase "64 KiB before the body are accepted, but not a chunk more" $
            for_ [(65536, headersRead), (65536 + chunk, Left InvalidResponse)] $ \(size, expected) -> do
                -- The first and the last line have 19 bytes.
                let (number, rest) = (size - 19) `divMod` 16000
                    response = ["HTTP/1.1 200 OK\r\n"] <> replicate number (headerOf 16000) <> [headerOf rest, "\r\n"]
                sum (map Char8.length response) @?= size
                answered expected response
        , testCase "the records of TLS count too" $
            for_ [(1000, headersRead), (30, Left InvalidResponse)] $ \(size, expected) ->
                withTlsPages siteCertificate (const (piecesOf size ("HTTP/1.1 200 OK\r\n" <> Char8.concat (replicate 3 (headerOf 16000)) <> "\r\n"))) $ \port _ -> do
                    fetched <- fetch (internet port) "https://site.example/"
                    fetched @?= expected
        , testCase "a website that never gets to its response is refused" $
            for_ [("", "HTTP/1.1 100 Continue\r\n\r\n"), ("", earlyHint), ("HTTP/1.1 200 OK\r\n", "not a header\r\n"), ("HTTP/1.1 200 OK\r\n", "x")] $ \(start, endless) ->
                answered (Left InvalidResponse) (start : repeat (Char8.concat (replicate 100 endless)))
        , testCase "an early hint before the response is accepted" $
            answered headersRead [earlyHint, "HTTP/1.1 200 OK\r\n\r\n"]
        ]

pageTests :: TestTree
pageTests =
    testGroup
        "Pages"
        [ testCase "something else than a complete HTTP response is refused"
            $ for_ [[], ["HTTP/1.1 200 OK\r\nA: b\r\n"], ["HTTP/1.1 200"], ["SSH-2.0-OpenSSH\r\n"], ["<html>\r\n\r\n"], ["HTTP/1.1 2oo OK\r\n\r\n"]]
            $ answered (Left InvalidResponse)
        , testCase "only a response with status 200 contains a page" $
            for_ [201, 202, 203, 204, 206, 226, 299, 400, 403, 404, 410, 500, 503, 999] $ \status ->
                answered (Left NoPage) ["HTTP/1.1 " <> Char8.pack (show @Int status) <> " Status\r\nContent-Type: text/html\r\n\r\n", content]
        , testCase "HTML and XHTML are pages, with parameters and in any letter case" $
            for_ ["text/html", "Text/HTML;charset=utf-8", "text/html ; charset=\"a;b\"", "application/xhtml+xml", "application/XHTML+xml; charset=utf-8"] $ \kind ->
                answered (Right content) (bodyOf ("Content-Type: " <> kind) [content])
        , testCase "other types are no pages, and neither is a missing one" $
            for_ ("X-Content-Type: text/html" : map ("Content-Type: " <>) ["", ";", "text/plain", "text/htmlx", "text/html, text/plain", "application/xml", "image/svg+xml", "application/json", "text/plain; text/html"]) $ \header ->
                answered (Left NoPage) (bodyOf header [content])
        , testCase "a body ends with its length, its last chunk, or its connection" $
            for_ (framed content) $ \(headers, body) ->
                answered (Right content) (bodyOf (Char8.intercalate "\r\n" (html : headers)) [body])
        , testCase "what arrived of an interrupted body is returned" $
            for_ (framed (content <> "rest")) $ \(headers, body) ->
                answered (Right content) (bodyOf (Char8.intercalate "\r\n" (html : headers)) [fst (Char8.breakSubstring "rest" body)])
        , testCase "a body arrives as the website sent it, also if it is compressed" $
            answered (Right "\x1f\x8b\x08") (bodyOf (html <> "\r\nContent-Encoding: gzip") ["\x1f\x8b\x08"])
        ]

bodyLimitTests :: TestTree
bodyLimitTests =
    testGroup
        "Limits of the body"
        [ testCase "the first MiB of a body is returned, and at most two chunks more" $ do
            let part = Char8.replicate 65536 'b'
            for_ [([], part), (["Content-Length: 1000000000"], part), (["Transfer-Encoding: chunked"], "10000\r\n" <> part <> "\r\n")] $ \(headers, endless) ->
                withPages (const (bodyOf (Char8.intercalate "\r\n" (html : headers)) (repeat endless))) $ \port _ -> do
                    fetched <- fetch (internet port) "http://site.example/"
                    let size = either (const 0) Char8.length fetched
                    assertBool (show (headers, size)) (size > 1048576 - 200 && size < 1048576 + 2 * chunk)
        , testCase "the records of TLS count too" $
            withTlsPages siteCertificate (const (bodyOf html (repeat (Char8.replicate 1000 'b')))) $ \port _ -> do
                fetched <- fetch (internet port) "https://site.example/"
                let size = either (const 0) Char8.length fetched
                assertBool (show size) (size > 1000000 && size < 1040000)
        , testCase "a body with endless trailers is returned" $
            answered (Right content) (bodyOf (html <> "\r\nTransfer-Encoding: chunked") ("4\r\npage\r\n0\r\n" : repeat (headerOf 100)))
        ]

memoryTests :: TestTree
memoryTests =
    testGroup
        "Memory"
        [ testCase "a fetch fails if it needs too much memory within the other limits" $ do
            answered (Left TooLarge) tinyChunks
            let manyNames = websiteCertificate (AltNameDNS "site.example" : replicate 20000 (AltNameDNS "a"))
            for_ [("tiny records" :: String, siteCertificate, bodyOf html (repeat "b")), ("many names", manyNames, page)] $ \(name, certificate, response) ->
                withTlsPages certificate (const response) $ \port _ -> do
                    fetched <- fetch (internet port) "https://site.example/"
                    (name, fetched) @?= (name, Left TooLarge)
        , testCase "a fetch starts no thread, whose memory wouldn’t count, for a website that asks for a certificate" $ do
            threads <- for [encrypted, encryptedAsking] $ \asking -> do
                asked <- newEmptyMVar
                let website' = asking siteCertificate (\receive _ -> receive >> putMVar asked () >> lasting)
                withListener website' $ \port ->
                    withAsync (fetch (internet port) "https://site.example/") $ \_ -> do
                        takeMVar asked
                        states <- listThreads >>= traverse threadStatus
                        pure (length (filter (`notElem` [ThreadFinished, ThreadDied]) states))
            threads @?= replicate 2 (minimum threads)
        , testCase "the memory that its caller needs doesn’t count" $
            withPages (const page) $ \port _ ->
                replicateM_ 2 $ do
                    _ <- evaluate (Char8.length (Char8.replicate 40000000 'b'))
                    fetch (internet port) "http://site.example/" >>= (@?= Right content)
        ]

titleTests :: TestTree
titleTests =
    testGroup
        "Titles"
        [ testCase "the title of a page is returned, and nothing that the page names is requested" $ do
            let linked =
                    [ "<!DOCTYPE html><html><head><base href=\"http://other.example/\"><link rel=stylesheet href=\"/style.css\">"
                    , "<meta http-equiv=refresh content=\"0; url=http://other.example/\"><script src=\"/script.js\"></script>"
                    , "<title>First &amp; last</title></head>"
                    , "<body><img src=\"http://other.example/image.png\"><iframe src=\"/frame\"></iframe></body></html>"
                    ]
            withPages (const (bodyOf (html <> "\r\nLink: </style.css>; rel=preload") linked)) $ \port requests -> do
                (network, attempts) <- recording (internet port)
                title <- titleOf network "http://site.example/"
                title @?= Just "First & last"
                requests >>= (@?= [requestFor "site.example" "/"])
                attempts >>= (@?= [(website, 80)])
        , testCase "the title of a page beyond the limit is found if it is at the start" $
            for_ [(["<title>First</title>"], Just "First"), ([Char8.replicate 1100000 ' ', "<title>First</title>"], Nothing)] $ \(start, expected) ->
                withPages (const (bodyOf html (start <> replicate 100 (Char8.replicate 65536 ' ')))) $ \port _ ->
                    titleOf (internet port) "http://site.example/" >>= (@?= expected)
        , testCase "a failure only means that there is no title" $
            withPages (const ["HTTP/1.1 404 Not Found\r\nContent-Type: text/html\r\n\r\n", "<title>Not Found</title>"]) $ \port _ ->
                for_ ["http://site.example/", "http://unknown.example/", "http://private.example/", "http://eselsohr.example/"] $ \url -> do
                    title <- titleOf (internet port) url
                    (url, title) @?= (url, Nothing)
        ]

timeTests :: TestTree
timeTests =
    testGroup
        "Time"
        [ testCase "a fetch ends after five seconds, whatever takes so long" $ do
            before <- openDescriptors
            let slowly parts receive send = receive >> traverse_ (\part -> send part >> threadDelay 400000) parts
                websites =
                    [ ("lookup", "http://site.example/", unencrypted (slowly []), \network -> network{resolveHost = const lasting})
                    , ("connection", "http://site.example/", unencrypted (slowly []), \network -> network{openConnection = \_ _ -> lasting})
                    , ("handshake", "https://site.example/", const lasting, id)
                    , ("headers", "http://site.example/", unencrypted (slowly ("HTTP/1.1 200 OK\r\n" : repeat "A: b\r\n")), id)
                    , ("redirects", "http://site.example/", unencrypted (\receive send -> threadDelay 1000000 >> slowly (redirect 302 "Location: /") receive send), id)
                    , ("body", "http://site.example/", unencrypted (slowly (bodyOf html (repeat "page"))), id)
                    , ("encrypted body", "https://site.example/", encrypted siteCertificate (slowly (bodyOf html (repeat "page"))), id)
                    ]
            results <- forConcurrently websites $ \(name, url, website', change) ->
                withListener website' $ \port -> do
                    start <- getMonotonicTime
                    fetched <- fetch (change (internet port)) url
                    end <- getMonotonicTime
                    pure (name :: String, fetched, round (end - start) :: Int)
            results @?= [(name, Left TooSlow, 5) | (name, _, _, _) <- websites]
            openDescriptors >>= (@?= before)
        , testCase "a fetch can be cancelled, and all connections are closed" $ do
            before <- openDescriptors
            for_ [[], ["HTTP/1.1 200 OK\r\n"], bodyOf html [content]] $ \parts ->
                withListener (unencrypted (\receive send -> receive >> traverse_ send parts >> lasting)) $ \port -> do
                    fetched <- timeout 100000 (fetch (internet port) "http://site.example/")
                    (parts, fetched) @?= (parts, Nothing)
            openDescriptors >>= (@?= before)
        ]

placeTests :: TestTree
placeTests =
    testGroup
        "Fetches at once"
        [ testCase "eight of twenty fetches connect, and the others fail before one of these ends" $
            withPages (const page) $ \port _ -> do
                released <- newEmptyMVar
                let network = internet port
                (recorder, attempts) <- recording network{openConnection = \address to -> readMVar released >> openConnection network address to}
                connector <- connectorOf recorder

                -- The second burst finds as many places as the first one.
                for_ [8, 16] $ \number -> do
                    (record, results) <- collecting
                    withAsync (replicateConcurrently_ 20 (fetchFrom connector "http://site.example/" >>= record)) $ \burst -> do
                        waitUntil ((== 12) . length <$> results)
                        waitUntil ((== number) . length <$> attempts)
                        putMVar released ()
                        wait burst
                    results >>= (@?= replicate 12 (Left TooManyFetches) <> replicate 8 (Right content))
                    attempts >>= (@?= number) . length
                    takeMVar released
        , testCase "a fetch frees its place, however it ends" $
            withPages (pages [("/", page), ("/tiny", tinyChunks)]) $ \port _ -> do
                let network = internet port
                    open address to = if publicAddress address == website then openConnection network address to else lasting
                connector <- connectorOf network{openConnection = open}
                for_ [("http://site.example/tiny", TooLarge), ("http://unknown.example/", NotConnected UnknownHost), ("http://eselsohr.example/", NotVisited LeadsToOwnHost)] $ \(url, expected) -> do
                    ended <- replicateM 8 (fetchFrom connector url)
                    (url, ended) @?= (url, replicate 8 (Left expected))
                    fetchFrom connector "http://site.example/" >>= (@?= Right content)
                replicateM 8 (timeout 10000 (fetchFrom connector "http://other.example/")) >>= (@?= replicate 8 Nothing)
                fetchFrom connector "http://site.example/" >>= (@?= Right content)
        ]

------------------------------------------------------------------------
-- Fetching
------------------------------------------------------------------------

answered :: Either PageFailure ByteString -> [ByteString] -> Assertion
answered expected response =
    withPages (const response) $ \port _ -> do
        fetched <- fetch (internet port) "http://site.example/"
        (take 2 response, fetched) @?= (take 2 response, expected)

fetch :: Network -> Text -> IO (Either PageFailure ByteString)
fetch network url = connectorOf network >>= (`fetchFrom` url)

fetchFrom :: Connector -> Text -> IO (Either PageFailure ByteString)
fetchFrom connector = fetchPage connector eselsohr . valid . parseWebUrl

titleOf :: Network -> Text -> IO (Maybe Text)
titleOf network url = do
    connector <- connectorOf network
    runEff $ \io -> fmap renderTitle <$> fetchTitle (publicWeb io connector eselsohr) (valid (parseWebUrl url))

------------------------------------------------------------------------
-- Requests and responses
------------------------------------------------------------------------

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

pages :: [(ByteString, [ByteString])] -> ByteString -> [ByteString]
pages responses request = case Char8.words request of
    _method : target : _ | Just response <- lookup target responses -> response
    _ -> ["HTTP/1.1 404 Not Found\r\n\r\n"]

page :: [ByteString]
page = bodyOf html [content]

content :: ByteString
content = "page"

html :: ByteString
html = "Content-Type: text/html"

bodyOf :: ByteString -> [ByteString] -> [ByteString]
bodyOf headers body = ("HTTP/1.1 200 OK\r\n" <> headers <> "\r\n\r\n") : body

earlyHint :: ByteString
earlyHint = "HTTP/1.1 103 Early Hints\r\nLink: </style.css>\r\n\r\n"

-- | An endless page that needs much more memory than bytes.
tinyChunks :: [ByteString]
tinyChunks = bodyOf (html <> "\r\nTransfer-Encoding: chunked") (repeat (Char8.concat (replicate 1000 "1\r\nb\r\n")))

framed :: ByteString -> [([ByteString], ByteString)]
framed body =
    [ (["Content-Length: " <> size], body)
    , (["Transfer-Encoding: chunked"], Char8.pack (showHex (Char8.length body) "") <> "\r\n" <> body <> "\r\n0\r\n\r\n")
    , ([], body)
    ]
  where
    size = Char8.pack (show (Char8.length body))

-- | The failure of a response without a type, whose headers were therefore read completely.
headersRead :: Either PageFailure ByteString
headersRead = Left NoPage

redirect :: Int -> ByteString -> [ByteString]
redirect status headers = ["HTTP/1.1 " <> Char8.pack (show status) <> " Moved\r\n" <> headers <> "\r\n\r\n"]

headerOf :: Int -> ByteString
headerOf size = "A: " <> Char8.replicate (size - 5) 'b' <> "\r\n"

piecesOf :: Int -> ByteString -> [ByteString]
piecesOf size text
    | Char8.null text = []
    | otherwise = Char8.take size text : piecesOf size (Char8.drop size text)

-- | The most bytes that the handler receives at once without TLS, by which a response can exceed a limit.
chunk :: Int
chunk = 8192
