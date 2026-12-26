{- |
Module      : ConfigTests
Description : Tests for parsing configuration values

Most tests of loading name the existing directories in a function.
With @doesDirectoryExist@, which the executable passes, regular files count as missing.
-}
module ConfigTests (configTests) where

import Bluefin.Eff (runPureEff)
import Bluefin.IO (effIO, runEff)
import Data.Either (isRight)
import Data.Text qualified as Text
import Eselsohr.Config
import Eselsohr.Fetch.Visit (parseOwnHost)
import Paths (osPath)
import System.Directory.OsPath (doesDirectoryExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.OsPath (pack, unsafeFromChar)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

configTests :: TestTree
configTests = testGroup "Configuration" [variableTests, listenerTests, originTests, quotaTests, loadingTests, messageTests]

variableTests :: TestTree
variableTests =
    testGroup
        "Variables"
        [ testCase "all values set" $
            fmap summary (parseConfig [dataDir, listen "[::1]:8080", origin "https://example.org", quota "20000"])
                @?= Right (osPath "/srv/eselsohr", PortListener "::1" 8080, "https://example.org", 20000)
        , testCase "an unset listener and an unset quota use the defaults" $
            fmap summary (parseConfig [dataDir, origin "http://localhost:6979"])
                @?= Right (osPath "/srv/eselsohr", PortListener "127.0.0.1" 6979, "http://localhost:6979", 5000)
        , testCase "variables of other programs, and entries of the environment without a value" $
            ownVariables (map osPath ["HOME=/root", "OTHER_ESELSOHR_LISTEN=1", "=", "", "ODD", "ESELSOHR_DATA_DIR=/a=b", "ESELSOHR_LISTEN"])
                @?= [("ESELSOHR_DATA_DIR", osPath "/a=b"), ("ESELSOHR_LISTEN", osPath "")]
        , testCase "a missing data directory" $
            parseConfig [origin "https://example.org"] @?= Left (MissingValue DataDirectoryVariable)
        , testCase "a missing public origin" $
            parseConfig [dataDir] @?= Left (MissingValue PublicOriginVariable)
        , testCase "an empty data directory" $
            parseConfig [("ESELSOHR_DATA_DIR", osPath ""), origin "https://example.org"]
                @?= Left (MalformedValue DataDirectoryVariable)
        , testCase "an empty listener does not fall back to the default" $
            parseConfig [dataDir, listen "", origin "https://example.org"]
                @?= Left (MalformedValue ListenVariable)
        , testCase "an empty quota does not fall back to the default" $
            parseConfig [dataDir, origin "https://example.org", quota ""]
                @?= Left (MalformedValue QuotaVariable)
        , testCase "an empty public origin" $
            parseConfig [dataDir, origin ""] @?= Left (MalformedValue PublicOriginVariable)
        , testCase "only the data directory can have a value that isn’t UTF-8" $ do
            let withoutUtf8 (name, value) = (name, value <> pack [unsafeFromChar '\xFF'])
            fmap configDataDirectory (parseConfig [withoutUtf8 dataDir, origin "https://example.org"]) @?= Right (snd (withoutUtf8 dataDir))
            parseConfig [dataDir, origin "https://example.org", withoutUtf8 (listen "/run/socket")] @?= Left (MalformedValue ListenVariable)
            parseConfig [dataDir, withoutUtf8 (origin "https://example.org")] @?= Left (MalformedValue PublicOriginVariable)
            parseConfig [dataDir, origin "https://example.org", withoutUtf8 (quota "20000")] @?= Left (MalformedValue QuotaVariable)
        , testCase "an unknown variable, whatever its value is" $
            mapM_
                (\name -> parseConfig [dataDir, origin "https://example.org", quota "20000", (name, osPath "")] @?= Left (UnknownVariable name))
                ["ESELSOHR_COLECTION_QUOTA", "ESELSOHR_COLLECTION_QUOTA_", "ESELSOHR_LISTEN ", "ESELSOHR_Listen", "ESELSOHR_"]
        , testCase "a misspelled variable is named instead of the missing one" $
            parseConfig [dataDir, ("ESELSOHR_ORIGIN", osPath "https://example.org")] @?= Left (UnknownVariable "ESELSOHR_ORIGIN")
        ]
  where
    summary config = (configDataDirectory config, configListener config, renderPublicOrigin (configPublicOrigin config), configQuota config)
    dataDir = ("ESELSOHR_DATA_DIR", osPath "/srv/eselsohr")
    listen value = ("ESELSOHR_LISTEN", osPath value)
    origin value = ("ESELSOHR_PUBLIC_ORIGIN", osPath value)
    quota value = ("ESELSOHR_COLLECTION_QUOTA", osPath value)

listenerTests :: TestTree
listenerTests =
    testGroup
        "Listener"
        [ testCase "accepted listeners" $
            map parseListener ["127.0.0.1:6979", "[::1]:6979", "[2001:db8::1]:80", "localhost:1", "Example.ORG:65535"]
                @?= map
                    Right
                    [ PortListener "127.0.0.1" 6979
                    , PortListener "::1" 6979
                    , PortListener "2001:db8::1" 80
                    , PortListener "localhost" 1
                    , PortListener "Example.ORG" 65535
                    ]
        , testCase "a host name has at most 253 characters, and each of its parts at most 63" $ do
            let accepted host = isRight (parseListener (host <> ":80"))
                named lengths = Text.intercalate "." [Text.replicate size "a" | size <- lengths]
            map (accepted . named) [[63], [64], [63, 63, 63, 61], [63, 63, 63, 62]] @?= [True, False, True, False]
        , testCase "only the last part of a host name can’t be a number" $
            map parseListener ["1.host2:80", "host.2:80"] @?= [Right (PortListener "1.host2" 80), Left (MalformedValue ListenVariable)]
        , testCase "accepted paths of sockets" $
            mapM_
                (\input -> (input, parseListener (Text.pack input)) @?= (input, Right (SocketListener (osPath input))))
                ["/run/eselsohr/socket", "/run/eselsohr:6979", "/~!", longestPath]
        , testCase "a socket that systemd passes" $ parseListener "systemd" @?= Right SystemdListener
        , testCase "rejected listeners" $
            mapM_
                (\input -> (input, parseListener input) @?= (input, Left (MalformedValue ListenVariable)))
                [ ""
                , "127.0.0.1"
                , ":6979"
                , "::1:6979"
                , "[::1]"
                , "[::1]6979"
                , "[::1:6979"
                , "[zz::1]:6979"
                , "127.0.0.1:0"
                , "127.0.0.1:65536"
                , "127.0.0.1:18446744073709551696"
                , "127.0.0.1:06979"
                , "127.0.0.1:+80"
                , "127.0.0.1: 80"
                , "999.1.1.1:80"
                , "-host:80"
                , "host_name:80"
                , "*:80"
                , "eselsohr/socket"
                , "./socket"
                , "unix:/run/eselsohr/socket"
                , "@eselsohr"
                , "Systemd"
                , "systemd:"
                , " /run/eselsohr/socket"
                , "/run/esel sohr/socket"
                , "/run/eselsohr/socket\n"
                , "/run/eselsohr/s\NULocket"
                , "/run/eselsohr/s\DELocket"
                , "/run/öhr/socket"
                , Text.pack longestPath <> "a"
                ]
        ]
  where
    longestPath = '/' : replicate 102 'a'

originTests :: TestTree
originTests =
    testGroup
        "Public origin"
        [ testCase "accepted origins are kept exactly" $
            mapM_
                (\input -> fmap renderPublicOrigin (parsePublicOrigin input) @?= Right input)
                [ "https://example.org"
                , "https://example.org:8443"
                , "https://xn--bcher-kva.example"
                , "https://192.0.2.1"
                , "https://[2001:db8::1]:443"
                , "http://localhost:6979"
                , "http://127.0.0.1"
                , "http://127.255.0.1:80"
                , "http://[::1]:6979"
                ]
        , testCase "plain HTTP needs a loopback host" $
            mapM_
                (\input -> (input, parsePublicOrigin input) @?= (input, Left InsecurePublicOrigin))
                ["http://example.org", "http://10.0.0.1", "http://localhost.example.org", "http://[2001:db8::1]", "http://[::2]"]
        , testCase "the own host has no port" $
            mapM_
                (\(input, host) -> (input, publicHost <$> either (const Nothing) Just (parsePublicOrigin input)) @?= (input, either (const Nothing) Just (parseOwnHost host)))
                [("https://example.org:8443", "example.org"), ("http://127.0.0.1:6979", "127.0.0.1"), ("https://[2001:db8::1]:443", "[2001:db8::1]")]
        , testCase "the host has to be possible in the URL of an article" $
            mapM_
                (\input -> (input, parsePublicOrigin input) @?= (input, Left InvalidPublicHost))
                ["https://ab--cd.example", "https://xn--ls8h.example"]
        , testCase "malformed origins" $
            mapM_
                (\input -> (input, parsePublicOrigin input) @?= (input, Left (MalformedValue PublicOriginVariable)))
                [ "https://example.org/"
                , "https://example.org/eselsohr"
                , "https://example.org?page=1"
                , "https://example.org#top"
                , "https://user@example.org"
                , "HTTPS://example.org"
                , "https://Example.org"
                , "https://[::A]"
                , "https://bücher.example"
                , "https://example.org:0"
                , "https://example.org:65536"
                , "https://example.org:18446744073709551696"
                , "https://example.org:"
                , "ftp://example.org"
                , "https://"
                , "https://[::1"
                , "example.org"
                , " https://example.org"
                ]
        ]

quotaTests :: TestTree
quotaTests =
    testGroup
        "Collection quota"
        [ testCase "accepted quotas have any size" $
            map parseQuota ["1", "10", "5000", "18446744073709551617"] @?= map Right [1, 10, 5000, 2 ^ (64 :: Int) + 1]
        , testCase "rejected quotas" $
            mapM_
                (\input -> (input, parseQuota input) @?= (input, Left (MalformedValue QuotaVariable)))
                ["", "0", "00", "05000", "-1", "+5000", "5,000", "5.000", "5_000", "5 000", " 5000", "5000 ", "5000\n", "5e3", "0x10", "٥", "many"]
        ]

loadingTests :: TestTree
loadingTests =
    testGroup
        "Loading"
        [ testCase "existing data and collections directories" $
            fmap collectionsDirectory (load ["/srv/eselsohr", "/srv/eselsohr/collections"]) @?= Right (osPath "/srv/eselsohr/collections")
        , testCase "a missing data directory" $
            load [] @?= Left MissingDataDirectory
        , testCase "a missing collections directory" $
            load ["/srv/eselsohr"] @?= Left MissingCollectionsDirectory
        , testCase "a malformed listener stops before the directory checks" $
            runPureEff (loadConfig (("ESELSOHR_LISTEN", osPath "") : required "/srv/eselsohr") (error "a directory was checked"))
                @?= Left (MalformedValue ListenVariable)
        , testCase "regular files are not directories" . withSystemTempDirectory "eselsohr-config" $ \root -> do
            let loadExisting dataDirectory = runEff $ \io -> loadConfig (required dataDirectory) (effIO io . doesDirectoryExist)
            writeFile (root </> "collections") ""

            loadExisting root >>= (@?= Left MissingCollectionsDirectory)
            loadExisting (root </> "collections") >>= (@?= Left MissingDataDirectory)
        ]
  where
    load directories = runPureEff (loadConfig (required "/srv/eselsohr") (pure . (`elem` map osPath directories)))
    required dataDirectory = [("ESELSOHR_DATA_DIR", osPath dataDirectory), ("ESELSOHR_PUBLIC_ORIGIN", osPath "https://example.org")]

messageTests :: TestTree
messageTests =
    testCase "operator messages name the variable" $ do
        let unknown = renderConfigError (UnknownVariable "ESELSOHR_COLECTION_QUOTA")
        mapM_ (\name -> assertBool (Text.unpack name) (name `Text.isInfixOf` unknown)) ("ESELSOHR_COLECTION_QUOTA" : map variableName [minBound .. maxBound])
        mapM_
            (\(err, variable) -> assertBool (show err) (variableName variable `Text.isPrefixOf` renderConfigError err))
            [ (MissingValue DataDirectoryVariable, DataDirectoryVariable)
            , (MissingValue ListenVariable, ListenVariable)
            , (MissingValue PublicOriginVariable, PublicOriginVariable)
            , (MalformedValue DataDirectoryVariable, DataDirectoryVariable)
            , (MalformedValue ListenVariable, ListenVariable)
            , (MalformedValue PublicOriginVariable, PublicOriginVariable)
            , (MalformedValue QuotaVariable, QuotaVariable)
            , (InsecurePublicOrigin, PublicOriginVariable)
            , (InvalidPublicHost, PublicOriginVariable)
            , (MissingDataDirectory, DataDirectoryVariable)
            , (MissingCollectionsDirectory, DataDirectoryVariable)
            ]
