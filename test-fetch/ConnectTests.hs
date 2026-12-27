{- |
Module      : ConnectTests
Description : Tests of the connections to websites
-}
module ConnectTests (connectTests) where

import Assertions (valid)
import Certificates
import Control.Concurrent (MVar, newEmptyMVar, putMVar, readMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (cancel, wait, withAsync)
import Control.Exception (ErrorCall (..), throwIO, try, tryJust, uninterruptibleMask_)
import Control.Monad (forever, replicateM_, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time (addUTCTime, nominalDay)
import Data.Traversable (for)
import Data.X509 (AltName (..))
import Eselsohr.Fetch.Address (Address (..), publicAddress)
import Eselsohr.Fetch.Connect
import Eselsohr.Fetch.Network
import Eselsohr.Fetch.Visit (startVisit)
import Eselsohr.WebUrl (parseWebUrl)
import Network.HTTP.Client.Internal (Connection, connectionRead)
import System.Directory (doesFileExist)
import System.Mem (getAllocationCounter, performMajorGC)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))
import Websites

connectTests :: FilePath -> TestTree
connectTests keyLog = testGroup "Connections" [destinationTests, answerTests, serverTests, attemptTests, certificateTests keyLog, cancellationTests]

------------------------------------------------------------------------
-- Addresses
------------------------------------------------------------------------

destinationTests :: TestTree
destinationTests =
    testGroup
        "Destinations with the resolver of the system"
        [ testCase "a local address is refused in every notation without an attempt to connect" $
            for_ ["localhost", "127.0.0.1", "127.1", "2130706433", "[::1]", "[::ffff:127.0.0.1]", "0.0.0.0", "169.254.169.254"] $ \host -> do
                -- The addresses of the server are missing, because they would also refuse some of these.
                (network, attempts) <- recording (answering "eselsohr.example" (ownAddress :| []) systemNetwork{serverAddressesFor = const (pure [])})
                connected <- connect network ("http://" <> host <> "/")
                (host, connected) @?= (host, Left NotPublic)
                attempts >>= (@?= [])
        , testCase "a public address passes the same checks" $
            for_ [("http://[2606:4700:4700::1111]/", (website6, 80)), ("https://9.9.9.9/", (website, 443))] $ \(url, destination) -> do
                -- Without a name server, the system only resolves the address in the URL.
                (network, attempts) <- recording (answering "eselsohr.example" (ownAddress :| []) systemNetwork{openConnection = openConnection unconnected})
                connected <- connect network url
                connected @?= Left Unreachable
                attempts >>= (@?= [destination])
        ]

answerTests :: TestTree
answerTests =
    testGroup
        "Answers of the resolver"
        [ testCase "a website with a public address is reached on the port of its scheme" $
            withWebsite $ \port -> do
                (network, attempts) <- recording (internet port)
                connected <- connect network "http://site.example/"
                connected @?= Right greeting
                attempts >>= (@?= [(website, 80)])
        , testCase "one refused address refuses the whole answer" $
            for_ [website :| [IPv4 10 0 0 1], IPv6 0xfe80 0 0 0 0 0 0 1 :| [website], website6 :| [IPv6 0 0 0 0 0 0xffff 0x7f00 1]] $ \addresses ->
                refused NotPublic (answering "site.example" addresses unconnected)
        , testCase "a host is looked up once, so no second answer replaces the checked one" $
            withWebsite $ \port -> do
                (record, lookups) <- collecting
                connected <- connect (internet port){resolveHost = \host -> record host >> resolveHost (internet port) host} "http://site.example/"
                connected @?= Right greeting
                lookups >>= (@?= ["site.example", "eselsohr.example"])
        , testCase "32 addresses are accepted, but not 33" $
            for_ [(32, Left Unreachable), (33, Left TooManyAddresses)] $ \(number, expected) -> do
                connected <- connect (answering "site.example" (IPv4 9 9 9 <$> 1 :| [2 .. number]) unconnected) "http://site.example/"
                (number, connected) @?= (number, expected)
        , testCase "an unknown name fails" $
            refused UnknownHost (lacking "site.example" unconnected)
        , testCase "a resolver that fails in another way also ends the fetch at once" $
            timeout 5000000 (refused UnknownHost unconnected{resolveHost = const (throwIO (ErrorCall "no resolver"))}) >>= (@?= Just ())
        ]

serverTests :: TestTree
serverTests =
    testGroup
        "Addresses of the server"
        [ testCase "a public address of an interface is refused" $
            refused NotPublic unconnected{serverAddressesFor = \address -> pure [address]}
        , testCase "a neighbor in an IPv6 network of the server is refused"
            $ refused NotPublic
            $ (answering "site.example" (IPv6 0x2606 0x4700 1 2 0 0 0 1 :| []) unconnected){serverAddressesFor = const (pure [IPv6 0x2606 0x4700 1 2 3 4 5 6])}
        , testCase "each address of an answer is compared with the ones of the server"
            $ refused NotPublic
            $ (answering "site.example" (website6 :| [website]) unconnected){serverAddressesFor = \address -> pure [address | address == website]}
        , testCase "the address of the public origin is refused" $
            refused NotPublic (answering "eselsohr.example" (website6 :| [website]) unconnected)
        , testCase "an address of the public origin is refused if a later answer lacks it" $
            visiting [(origin (ownAddress :| [website]), "http://other.example/", Unreachable), (origin (ownAddress :| []), "http://site.example/", NotPublic)]
        , testCase "a new address of the public origin is refused from the next connection on" $
            visiting [(origin (ownAddress :| []), "http://site.example/", Unreachable), (origin (ownAddress :| [website]), "http://site.example/", NotPublic)]
        , testCase "nothing is connected if the addresses of the server are unknown, even if earlier ones are known"
            $ for_
                [ lacking "eselsohr.example" unconnected
                , unconnected{serverAddressesFor = const (ioError (userError "no descriptors left"))}
                ]
            $ \later -> do
                refused UnknownServer later
                visiting [(unconnected, "http://site.example/", Unreachable), (later, "http://site.example/", UnknownServer)]
        , testCase "refused addresses leave nothing behind that costs a later fetch memory" $ do
            connector <- connectorOf unconnected
            let fetchAllocates = do
                    before <- getAllocationCounter
                    readFrom connector "http://site.example/" >>= (@?= Left Unreachable)
                    (before -) <$> getAllocationCounter
            first <- fetchAllocates
            replicateM_ 5000 $ readFrom connector "http://proxy.example/" >>= (@?= Left NotPublic)
            later <- fetchAllocates
            assertBool (show (first, later)) (later < 2 * first)
        , testCase "an unknown host of the public origin is reported once, and no fetch waits for the report" $ do
            (report, reports) <- collecting
            connector <- newConnector (lacking "eselsohr.example" unconnected) authority (pure issued) eselsohr (report () >> lasting)
            replicateM_ 5 $ timeout 5000000 (readFrom connector "http://site.example/") >>= (@?= Just (Left UnknownServer))
            waitUntil (not . null <$> reports)
            reports >>= (@?= [()])
        , testCase "an unknown host of the public origin is reported even if the fetch has ended before" $ do
            (report, reports) <- collecting
            asked <- newEmptyMVar
            answered <- newEmptyMVar
            let network = lacking "eselsohr.example" unconnected
                slow host = when (host == "eselsohr.example") (putMVar asked () >> foreignWait answered) >> resolveHost network host
            connector <- newConnector network{resolveHost = slow} authority (pure issued) eselsohr (report ())
            withAsync (readFrom connector "http://site.example/") (const (takeMVar asked))
            reports >>= (@?= [])
            putMVar answered ()
            waitUntil (not . null <$> reports)
        , testCase "no other failure is reported"
            $ for_
                [ (UnknownHost, lacking "site.example" unconnected)
                , (UnknownServer, unconnected{serverAddressesFor = const (ioError (userError "no interfaces"))})
                , (NotPublic, unconnected{serverAddressesFor = \address -> pure [address]})
                , (Unreachable, unconnected)
                ]
            $ \(expected, network) -> do
                (report, reports) <- collecting
                connector <- newConnector network authority (pure issued) eselsohr (report ())
                connected <- readFrom connector "http://site.example/"
                threadDelay 10000
                reported <- reports
                (connected, reported) @?= (Left expected, [])
        ]
  where
    origin addresses = answering "eselsohr.example" addresses unconnected

-- | Connect to one URL after the other with the same connector, while the network changes.
visiting :: [(Network, Text, ConnectFailure)] -> Assertion
visiting visits = do
    current <- newIORef unconnected
    connector <-
        connectorOf
            Network
                { resolveHost = \host -> readIORef current >>= (`resolveHost` host)
                , serverAddressesFor = \address -> readIORef current >>= (`serverAddressesFor` address)
                , openConnection = \address port -> readIORef current >>= \network -> openConnection network address port
                }
    for_ visits $ \(network, url, expected) -> do
        writeIORef current network
        connected <- readFrom connector url
        (url, connected) @?= (url, Left expected)

attemptTests :: TestTree
attemptTests =
    testGroup
        "Several addresses"
        [ testCase "an address without a route or without an answer is skipped" $
            for_ [openConnection unconnected, \_ _ -> lasting] $ \failing ->
                withWebsite $ \port -> do
                    let open address = case publicAddress address of
                            IPv6{} -> failing address
                            IPv4{} -> openConnection (internet port) address
                    (network, attempts) <- recording (answering "site.example" (website6 :| [website]) unconnected{openConnection = open})
                    connected <- connect network "http://site.example/"
                    connected @?= Right greeting
                    attempts >>= (@?= [(website6, 80), (website, 80)])
        , testCase "a website that nobody answers for is unreachable" $ do
            port <- closedPort
            connect (internet port) "http://site.example/" >>= (@?= Left Unreachable)
        ]

------------------------------------------------------------------------
-- Certificates
------------------------------------------------------------------------

certificateTests :: FilePath -> TestTree
certificateTests keyLog =
    testGroup
        "Certificates"
        [ testCase "a certificate for the host is accepted, whose name is sent without a dot at the end" $
            withTlsWebsite (websiteCertificate [AltNameDNS "site.example", AltNameDNS "site.0xample"]) $ \port requested -> do
                for_ ["https://site.example/", "https://site.example./", "https://site.0xample/"] $ \url -> do
                    connected <- connect (internet port) url
                    (url, connected) @?= (url, Right greeting)
                requested >>= (@?= [Just "site.example", Just "site.example", Just "site.0xample"])
        , testCase "a certificate for the address is accepted if the host is one, and no name is sent" $
            withTlsWebsite (websiteCertificate [AltNameIP "\9\9\9\9", AltNameIP "\x26\x06\x47\0\x47\0\0\0\0\0\0\0\0\0\x11\x11"]) $ \port requested -> do
                let literals = ["https://9.9.9.9/", "https://0x09090909/", "https://9.0x90909/", "https://[2606:4700:4700::1111]/"]
                for_ literals $ \url -> do
                    connected <- connect (internet port) url
                    (url, connected) @?= (url, Right greeting)
                requested >>= (@?= (Nothing <$ literals))
        , testCase "a certificate that contains the address as a name is refused" $
            withTlsWebsite (websiteCertificate [AltNameDNS "9.9.9.9", AltNameIP "\9\9\9\8"]) $ \port _ ->
                connect (internet port) "https://9.9.9.9/" >>= (@?= Left Untrusted)
        , testCase "a certificate for another host or from an unknown authority is refused" $
            for_ [("another host" :: String, websiteCertificate [AltNameDNS "other.example"]), ("an unknown authority", foreignCertificate)] $ \(name, certificate) ->
                withTlsWebsite certificate $ \port _ -> do
                    connected <- connect (internet port) "https://site.example/"
                    (name, connected) @?= (name, Left Untrusted)
        , testCase "a certificate is refused before and after its validity" $
            withTlsWebsite siteCertificate $ \port _ ->
                for_ [(-1, Left Untrusted), (0, Right greeting), (nominalDay, Right greeting), (nominalDay + 1, Left Untrusted)] $ \(later, expected) -> do
                    connector <- newConnector (internet port) authority (pure (addUTCTime later issued)) eselsohr (pure ())
                    connected <- readFrom connector "https://site.example/"
                    (later, connected) @?= (later, expected)
        , testCase "a website without TLS is refused" $
            withWebsite $ \port ->
                connect (internet port) "https://site.example/" >>= (@?= Left Untrusted)
        , testCase "the certificates of the authorities are evaluated before the first connection" $ do
            created <- try (newConnector unconnected unreadableAuthority (pure issued) eselsohr (pure ()))
            either (\(ErrorCall message) -> message) (const "not evaluated") created @?= "unreadable"
        , testCase "a website that asks for a certificate gets none, and the same limit applies to what it sends" $ do
            let endless _ send = forever (send (ByteString.replicate 10000 0))
                receivedFrom connection = tryJust connectionError (connectionRead connection) >>= either (const (pure [])) (\chunk -> (chunk :) <$> receivedFrom connection)
            counts <- for [encrypted, encryptedAsking] $ \asking ->
                withListener (asking siteCertificate endless) $ \port -> do
                    connector <- connectorOf (internet port)
                    fmap (map ByteString.length) <$> connecting connector "https://site.example/" receivedFrom
            counts @?= replicate 2 (Right (replicate 7 10000))
        , testCase "the keys of a connection aren’t written to a file" $
            withTlsWebsite siteCertificate $ \port _ -> do
                connect (internet port) "https://site.example/" >>= (@?= Right greeting)
                doesFileExist keyLog >>= (@?= False)
        ]

------------------------------------------------------------------------
-- Cancellation
------------------------------------------------------------------------

cancellationTests :: TestTree
cancellationTests =
    testGroup
        "Cancellation"
        [ testCase "a lookup that never ends can be left, but occupies one of eight places" $
            for_ ["site.example", "eselsohr.example"] $ \slow ->
                withWebsite $ \port -> do
                    (record, lookups) <- collecting
                    answered <- newEmptyMVar
                    let resolve host = when (host == slow) (record host >> foreignWait answered) >> resolveHost (internet port) host
                    connector <- connectorOf (internet port){resolveHost = resolve}
                    let reading = readFrom connector "http://site.example/"
                    -- Each fetch is cancelled as soon as its slow lookup has begun.
                    for_ [1 .. 8] $ \number ->
                        withAsync reading (const (waitUntil ((== number) . length <$> lookups)))
                    ninth <- timeout 5000000 reading
                    (slow, ninth) @?= (slow, Just (Left TooManyLookups))
                    lookups >>= (@?= replicate 8 slow)

                    putMVar answered ()
                    waitUntil ((/= Left TooManyLookups) <$> reading)
                    reading >>= (@?= Right greeting)
        , testCase "an attempt to connect that never ends can be left" $ do
            attempted <- newEmptyMVar
            withAsync (connect unconnected{openConnection = \_ _ -> putMVar attempted () >> lasting} "http://site.example/") $ \reading -> do
                takeMVar attempted
                timeout 5000000 (cancel reading) >>= (@?= Just ())
        , testCase "a TLS handshake that never ends can be left, and its connection is closed" $ do
            before <- openDescriptors
            withListener (const lasting) $ \port ->
                timeout 100000 (connect (internet port) "https://site.example/") >>= (@?= Nothing)
            openDescriptors >>= (@?= before)
        , testCase "a garbage collection during the last read doesn’t close the connection" $
            for_ [("http://site.example/", unencrypted), ("https://site.example/", encrypted siteCertificate)] $ \(url, talk) -> do
                collected <- newEmptyMVar
                withListener (talk (\_ send -> readMVar collected >> send greeting)) $ \port ->
                    withAsync (connect (internet port) url) $ \reading -> do
                        threadDelay 100000
                        performMajorGC
                        threadDelay 10000
                        putMVar collected ()
                        connected <- wait reading
                        (url, connected) @?= (url, Right greeting)
        , testCase "a connection is closed if its user fails or is cancelled" $ do
            before <- openDescriptors
            for_ ["http://site.example/", "https://site.example/"] $ \url ->
                withTlsWebsite siteCertificate $ \port _ -> do
                    connector <- connectorOf (internet port)
                    failed <- try (connecting connector url (const (throwIO (ErrorCall "failed"))))
                    failed @?= (Left (ErrorCall "failed") :: Either ErrorCall (Either ConnectFailure ()))
                    cancelled <- timeout 100000 (connecting connector url (const lasting))
                    cancelled @?= (Nothing :: Maybe (Either ConnectFailure ()))
            openDescriptors >>= (@?= before)
        ]

------------------------------------------------------------------------
-- Connecting
------------------------------------------------------------------------

-- | Return the first bytes that a website sends.
connect :: Network -> Text -> IO (Either ConnectFailure ByteString)
connect network url = connectorOf network >>= (`readFrom` url)

readFrom :: Connector -> Text -> IO (Either ConnectFailure ByteString)
readFrom connector url = connecting connector url connectionRead

connecting :: Connector -> Text -> (Connection -> IO a) -> IO (Either ConnectFailure a)
connecting connector url use = do
    left <- newIORef 65536
    withConnection connector left (valid (startVisit eselsohr (valid (parseWebUrl url)))) use

-- | Wait like a foreign call, which nothing interrupts.
foreignWait :: MVar () -> IO ()
foreignWait = uninterruptibleMask_ . readMVar

-- | The website fails like this without an attempt to connect.
refused :: ConnectFailure -> Network -> Assertion
refused expected network = do
    (recorder, attempts) <- recording network
    connected <- connect recorder "https://site.example/"
    connected @?= Left expected
    attempts >>= (@?= [])
