{- |
Module      : ConnectTests
Description : Tests of the connections to websites

'connectTests' open connections with 'withConnection'.
Those of forbidden destinations use the actions of the operating system, and a record shows that they attempt no connection.
All others reach a website of "Websites" through an invented internet.
-}
module ConnectTests (connectTests) where

import Certificates
import Control.Concurrent (newEmptyMVar, putMVar, readMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (cancel, wait, withAsync)
import Control.Exception (ErrorCall (..), throwIO, try, tryJust, uninterruptibleMask_)
import Control.Monad (forever, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Time (UTCTime, addUTCTime, nominalDay)
import Data.Traversable (for)
import Data.X509 (AltName (..))
import Eselsohr.Fetch.Address (Address (..), AnswerRefusal (..), publicAddress)
import Eselsohr.Fetch.Connect
import Eselsohr.Fetch.Network
import Eselsohr.Fetch.Visit (Visit, parseOwnHost, startVisit)
import Eselsohr.WebUrl (parseWebUrl)
import Network.HTTP.Client.Internal (connectionRead)
import System.Directory (doesFileExist)
import System.Mem (performMajorGC)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Websites

connectTests :: FilePath -> TestTree
connectTests keyLog =
    testGroup
        "Connections"
        [ testGroup
            "Forbidden destinations"
            [ testCase "a local address is refused in every notation without an attempt to connect" $
                for_ ["localhost", "127.0.0.1", "127.1", "2130706433", "[::1]", "[::ffff:127.0.0.1]", "0.0.0.0", "169.254.169.254"] $ \host -> do
                    (network, attempts) <- recording systemNetwork
                    connected <- connect network (visitTo ("http://" <> host <> "/"))
                    (host, connected) @?= (host, Left (Refused NotPublic))
                    attempts >>= (@?= [])
            , testCase "a public address passes the same checks" $
                for_ [("http://[2606:4700:4700::1111]/", (website6, 80)), ("https://9.9.9.9/", (website, 443))] $ \(url, destination) -> do
                    (network, attempts) <- recording systemNetwork{openConnection = \_ _ -> ioError (userError "not in this test")}
                    -- The address of the public origin has to be known without a name server too.
                    connected <- connect network (visitBeside "192.0.2.1" url)
                    connected @?= Left Unreachable
                    attempts >>= (@?= [destination])
            ]
        , testGroup
            "Answers of the resolver"
            [ testCase "a website with a public address is reached on the port of its scheme" $
                withWebsite $ \port -> do
                    (network, attempts) <- recording (internet names port)
                    connected <- connect network (visitTo "http://site.example/")
                    connected @?= Right greeting
                    attempts >>= (@?= [(website, 80)])
            , testCase "one refused address refuses the whole answer" $
                for_ [[website, IPv4 10 0 0 1], [IPv6 0xfe80 0 0 0 0 0 0 1, website], [website6, IPv6 0 0 0 0 0 0xffff 0x7f00 1]] $ \answer ->
                    refused (Refused NotPublic) (internet [("site.example", answer), eselsohr] 1)
            , testCase "an answer that changes after the lookup isn’t asked for" $
                withWebsite $ \port -> do
                    lookups <- newIORef []
                    let changing host = do
                            earlier <- atomicModifyIORef' lookups (\seen -> (host : seen, filter (== host) seen))
                            pure $ case (host, earlier) of
                                ("site.example", []) -> [website]
                                ("site.example", _) -> [IPv4 127 0 0 1]
                                _ -> [IPv4 192 0 2 1]
                    (network, attempts) <- recording (internet [] port){resolveHost = changing}
                    connected <- connect network (visitTo "http://site.example/")
                    connected @?= Right greeting
                    attempts >>= (@?= [(website, 80)])
                    readIORef lookups >>= (@?= ["eselsohr.example", "site.example"])
            , testCase "32 addresses are accepted, but not 33" $
                for_ [(32, Left Unreachable), (33, Left TooManyAddresses)] $ \(number, expected) -> do
                    let network = internet [("site.example", [IPv4 9 9 9 host | host <- [1 .. number]]), eselsohr] 1
                    connected <- connect network{openConnection = \_ _ -> ioError (userError "no route")} (visitTo "http://site.example/")
                    (number, connected) @?= (number, expected)
            , testCase "an answer without an address and an unknown name fail" $ do
                refused (Refused NoAddress) (internet [("site.example", []), eselsohr] 1)
                refused UnknownHost (internet [eselsohr] 1)
            ]
        , testGroup
            "Addresses of the server"
            [ testCase "a public address of an interface is refused" $
                refused (Refused NotPublic) (internet names 1){serverAddressesFor = \address -> pure [address]}
            , testCase "a neighbor in an IPv6 network of the server is refused" $
                refused
                    (Refused NotPublic)
                    (internet [("site.example", [IPv6 0x2606 0x4700 1 2 0 0 0 1]), eselsohr] 1)
                        { serverAddressesFor = const (pure [IPv6 0x2606 0x4700 1 2 3 4 5 6])
                        }
            , testCase "each address of an answer is compared with the ones of the server" $
                refused
                    (Refused NotPublic)
                    (internet [("site.example", [website6, website]), eselsohr] 1)
                        { serverAddressesFor = \address -> pure [address | address == website]
                        }
            , testCase "the address of the public origin is refused" $
                refused (Refused NotPublic) (internet [("site.example", [website]), ("eselsohr.example", [website6, website])] 1)
            , testCase "an unknown host of the public origin is reported once, also after the fetch, and no fetch waits for the report" $ do
                reported <- newIORef (0 :: Int)
                asked <- newIORef (0 :: Int)
                answered <- newEmptyMVar
                let count counter = atomicModifyIORef' counter (\number -> (number + 1, ()))
                    network = internet [("site.example", [website])] 1
                    slow host = do
                        -- Like a foreign call, this wait can’t be interrupted.
                        when (host == "eselsohr.example") (count asked >> uninterruptibleMask_ (readMVar answered))
                        resolveHost network host
                connector <- newConnector network{resolveHost = slow} authority (pure issued) (count reported >> forever (threadDelay 1000000))
                let connecting = withConnection connector 65536 (visitTo "http://site.example/") (const . connectionRead)

                for_ [1 .. 8] $ \number ->
                    withAsync connecting (const (waitUntil ((== number) <$> readIORef asked)))
                connecting >>= (@?= Left TooManyLookups)
                readIORef reported >>= (@?= 0)

                putMVar answered ()
                waitUntil ((== 1) <$> readIORef reported)
                waitUntil ((/= Left TooManyLookups) <$> connecting)
                timeout 5000000 connecting >>= (@?= Just (Left UnknownServer))
                readIORef reported >>= (@?= 1)
            , testCase "no other failure is reported"
                $ for_
                    [ (UnknownHost, internet [eselsohr] 1)
                    , (UnknownServer, (internet names 1){serverAddressesFor = \_ -> ioError (userError "no interfaces")})
                    , (Refused NotPublic, (internet names 1){serverAddressesFor = \address -> pure [address]})
                    , (Unreachable, (internet names 1){openConnection = \_ _ -> ioError (userError "no route")})
                    ]
                $ \(expected, network) -> do
                    reported <- newEmptyMVar
                    connector <- newConnector network authority (pure issued) (putMVar reported ())
                    connected <- withConnection connector 65536 (visitTo "http://site.example/") (const . connectionRead)
                    connected @?= Left expected
                    early <- timeout 10000 (takeMVar reported)
                    (expected, early) @?= (expected, Nothing)
            , testCase "an address of the public origin is refused if a later answer lacks it" $ do
                lookups <- newIORef (0 :: Int)
                let answers = [("site.example", [website]), ("other.example", [website6])]
                    partial host
                        | host == "eselsohr.example" = do
                            earlier <- atomicModifyIORef' lookups (\number -> (number + 1, number))
                            pure (IPv6 0x2a00 0 0 0 0 0 0 1 : [website | earlier == 0])
                        | otherwise = resolveHost (internet answers 1) host
                connector <- newConnector (internet answers 1){resolveHost = partial} authority (pure issued) (pure ())
                for_ [("http://other.example/", Unreachable), ("http://site.example/", Refused NotPublic)] $ \(url, expected) -> do
                    connected <- withConnection connector 65536 (visitTo url) (const . connectionRead)
                    (url, connected) @?= (url, Left expected)
            , testCase "nothing is connected if the addresses of the server are unknown" $ do
                refused UnknownServer (internet [("site.example", [website])] 1)
                refused UnknownServer (internet [("site.example", [website]), ("eselsohr.example", [])] 1)
                refused UnknownServer (internet names 1){serverAddressesFor = const (ioError (userError "no descriptors left"))}
            ]
        , testGroup
            "Several addresses"
            [ testCase "an address without a route or without an answer is skipped" $
                for_ [ioError (userError "no route"), forever (threadDelay 1000000)] $ \failing ->
                    withWebsite $ \port -> do
                        let working = internet [("site.example", [website6, website]), eselsohr] port
                            open address destination = case publicAddress address of
                                IPv6{} -> failing
                                IPv4{} -> openConnection working address destination
                        (network, attempts) <- recording working{openConnection = open}
                        connected <- connect network (visitTo "http://site.example/")
                        connected @?= Right greeting
                        attempts >>= (@?= [(website6, 80), (website, 80)])
            , testCase "a website that nobody answers for is unreachable" $ do
                port <- withWebsite pure
                connected <- connect (internet names port) (visitTo "http://site.example/")
                connected @?= Left Unreachable
            ]
        , testGroup
            "Certificates"
            [ testCase "a certificate for the host is accepted, whose name is sent without a dot at the end" $
                withTlsWebsite (websiteCertificate [AltNameDNS "site.example", AltNameDNS "site.0xample"]) $ \port requested -> do
                    for_ ["https://site.example/", "https://site.example./", "https://site.0xample/"] $ \url -> do
                        connected <- connect (internet names port) (visitTo url)
                        (url, connected) @?= (url, Right greeting)
                    requested >>= (@?= [Just "site.example", Just "site.example", Just "site.0xample"])
            , testCase "a certificate for another host is refused" $
                withTlsWebsite (websiteCertificate [AltNameDNS "other.example"]) $ \port _ ->
                    refused Untrusted (internet names port)
            , testCase "a certificate from an unknown authority is refused" $
                withTlsWebsite (foreignCertificate [AltNameDNS "site.example"]) $ \port _ ->
                    refused Untrusted (internet names port)
            , testCase "a certificate is refused before and after its validity" $
                withTlsWebsite (websiteCertificate [AltNameDNS "site.example"]) $ \port _ ->
                    for_ [(-1, Left Untrusted), (0, Right greeting), (nominalDay, Right greeting), (nominalDay + 1, Left Untrusted)] $ \(later, expected) -> do
                        connected <- connectAt (addUTCTime later issued) (internet names port) (visitTo "https://site.example/")
                        (later, connected) @?= (later, expected)
            , testCase "a certificate for the address is accepted if the host is one, and no name is sent" $
                withTlsWebsite (websiteCertificate [AltNameIP "\9\9\9\9", AltNameIP "\x26\x06\x47\0\x47\0\0\0\0\0\0\0\0\0\x11\x11"]) $ \port requested -> do
                    let literals = ["https://9.9.9.9/", "https://0x09090909/", "https://9.0x90909/", "https://[2606:4700:4700::1111]/"]
                    for_ literals $ \url -> do
                        connected <- connect (internet names port) (visitTo url)
                        (url, connected) @?= (url, Right greeting)
                    requested >>= (@?= (Nothing <$ literals))
            , testCase "a certificate that contains the address as a name is refused" $
                withTlsWebsite (websiteCertificate [AltNameDNS "9.9.9.9", AltNameIP "\9\9\9\8"]) $ \port _ -> do
                    connected <- connect (internet names port) (visitTo "https://9.9.9.9/")
                    connected @?= Left Untrusted
            , testCase "a website without TLS is refused" $
                withWebsite (refused Untrusted . internet names)
            , testCase "the certificates of the authorities are evaluated before the first connection" $ do
                created <- try (newConnector (internet names 1) unreadableAuthority (pure issued) (pure ()))
                either (\(ErrorCall message) -> message) (const "not evaluated") created @?= "unreadable"
            , testCase "a website that asks for a certificate gets none, and the same limit applies to what it sends" $ do
                let endless _ send = forever (send (ByteString.replicate 10000 0))
                    receivedFrom connection = tryJust connectionError (connectionRead connection) >>= either (const (pure [])) (\chunk -> (chunk :) <$> receivedFrom connection)
                counts <- for [encrypted, encryptedAsking] $ \asking ->
                    withListener (asking (websiteCertificate [AltNameDNS "site.example"]) (const (pure ())) endless) $ \port -> do
                        connector <- newConnector (internet names port) authority (pure issued) (pure ())
                        fmap (map ByteString.length) <$> withConnection connector 65536 (visitTo "https://site.example/") (const . receivedFrom)
                counts @?= replicate 2 (Right (replicate 7 10000))
            , testCase "the keys of a connection aren’t written to a file" $
                withTlsWebsite (websiteCertificate [AltNameDNS "site.example"]) $ \port _ -> do
                    connected <- connect (internet names port) (visitTo "https://site.example/")
                    connected @?= Right greeting
                    doesFileExist keyLog >>= (@?= False)
            ]
        , testGroup
            "Cancellation"
            [ testCase "a lookup that never ends can be left, but occupies one of eight places" $
                withWebsite $ \port -> do
                    answered <- newEmptyMVar
                    asked <- newIORef (0 :: Int)
                    let slow host = do
                            atomicModifyIORef' asked (\number -> (number + 1, ()))
                            -- Like a foreign call, this wait can’t be interrupted.
                            uninterruptibleMask_ (readMVar answered)
                            resolveHost (internet names port) host
                    connector <- newConnector (internet names port){resolveHost = slow} authority (pure issued) (pure ())
                    let connecting = withConnection connector 65536 (visitTo "http://site.example/") (const . connectionRead)
                    for_ [1 .. 8] $ \number ->
                        withAsync connecting (const (waitUntil ((== number) <$> readIORef asked)))
                    timeout 5000000 connecting >>= (@?= Just (Left TooManyLookups))
                    readIORef asked >>= (@?= 8)

                    putMVar answered ()
                    waitUntil ((/= Left TooManyLookups) <$> connecting)
                    connecting >>= (@?= Right greeting)
            , testCase "an attempt to connect that never ends can be left" $ do
                attempted <- newEmptyMVar
                let network = (internet names 1){openConnection = \_ _ -> putMVar attempted () >> forever (threadDelay 1000000)}
                withAsync (connect network (visitTo "http://site.example/")) $ \connecting -> do
                    takeMVar attempted
                    ended <- timeout 5000000 (cancel connecting)
                    ended @?= Just ()
            , testCase "a TLS handshake that never ends can be left, and its connection is closed" $ do
                before <- openDescriptors
                withListener (const (forever (threadDelay 1000000))) $ \port -> do
                    connected <- timeout 100000 (connect (internet names port) (visitTo "https://site.example/"))
                    connected @?= Nothing
                openDescriptors >>= (@?= before)
            , testCase "a garbage collection during the last read doesn’t close the connection" $
                for_ [("http://site.example/", unencrypted), ("https://site.example/", encrypted (websiteCertificate [AltNameDNS "site.example"]) (const (pure ())))] $ \(url, talk) -> do
                    collected <- newEmptyMVar
                    withListener (talk (\_ send -> readMVar collected >> send greeting)) $ \port ->
                        withAsync (connect (internet names port) (visitTo url)) $ \reading -> do
                            threadDelay 100000
                            performMajorGC
                            threadDelay 10000
                            putMVar collected ()
                            connected <- wait reading
                            (url, connected) @?= (url, Right greeting)
            , testCase "a connection is closed if its user fails or is cancelled" $ do
                before <- openDescriptors
                for_ ["http://site.example/", "https://site.example/"] $ \url ->
                    withTlsWebsite (websiteCertificate [AltNameDNS "site.example"]) $ \port _ -> do
                        connector <- newConnector (internet names port) authority (pure issued) (pure ())
                        failed <- try (withConnection connector 65536 (visitTo url) (\_ _ -> throwIO (ErrorCall "failed")))
                        failed @?= (Left (ErrorCall "failed") :: Either ErrorCall (Either ConnectFailure ()))
                        cancelled <- timeout 100000 (withConnection connector 65536 (visitTo url) (\_ _ -> forever (threadDelay 1000000)))
                        cancelled @?= (Nothing :: Maybe (Either ConnectFailure ()))
                openDescriptors >>= (@?= before)
            ]
        ]

-- | Connect at a time when the certificates are valid, and return the first bytes that the website sends.
connect :: Network -> Visit -> IO (Either ConnectFailure ByteString)
connect = connectAt issued

connectAt :: UTCTime -> Network -> Visit -> IO (Either ConnectFailure ByteString)
connectAt now network visit = do
    connector <- newConnector network authority (pure now) (pure ())
    withConnection connector 65536 visit (const . connectionRead)

-- | Check that a visit of @https://site.example/@ fails without a connection, except for one that TLS ends.
refused :: ConnectFailure -> Network -> Assertion
refused expected network = do
    (recorder, attempts) <- recording network
    connected <- connect recorder (visitTo "https://site.example/")
    connected @?= Left expected
    attempts >>= (@?= [(website, 443) | expected == Untrusted])

visitTo :: Text -> Visit
visitTo = visitBeside "eselsohr.example"

-- | Visit a URL while Eselsohr itself has the given host.
visitBeside :: Text -> Text -> Visit
visitBeside own url = valid (startVisit (valid (parseOwnHost own)) (valid (parseWebUrl url)))
  where
    valid :: (Show err) => Either err a -> a
    valid = either (error . show) id

names :: [(Text, [Address])]
names =
    [ ("site.example", [website])
    , ("site.example.", [website])
    , ("site.0xample", [website])
    , ("9.9.9.9", [website])
    , ("0x09090909", [website])
    , ("9.0x90909", [website])
    , ("[2606:4700:4700::1111]", [website6])
    , eselsohr
    ]

-- | The address of the public origin, which isn’t one of the websites.
eselsohr :: (Text, [Address])
eselsohr = ("eselsohr.example", [IPv4 192 0 2 1])

website :: Address
website = IPv4 9 9 9 9

website6 :: Address
website6 = IPv6 0x2606 0x4700 0x4700 0 0 0 0 0x1111
