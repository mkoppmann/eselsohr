{- |
Module      : WebUrlTests
Description : Accepted, normalized, and rejected URLs, their parts, and references
-}
module WebUrlTests (webUrlTests) where

import Assertions (gives, valid)
import Characters (controls, whitespace)
import Data.Either (isLeft, isRight)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (mkTitle, urlTitle)
import Eselsohr.WebUrl
import Test.Tasty (TestTree, localOption, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, QuickCheckTests (..), checkCoverage, chooseInt, cover, elements, forAll, frequency, listOf, oneof, resize, testProperty, vectorOf, (===))

webUrlTests :: TestTree
webUrlTests = localOption (QuickCheckTests 500) $ testGroup "WebUrl" [parserTests, partTests, referenceTests]

------------------------------------------------------------------------
-- Whole URLs
------------------------------------------------------------------------

parserTests :: TestTree
parserTests =
    testGroup
        "Whole URLs"
        [ testCase "the scheme and the host are normalized, and Unicode text and brackets after them are encoded" $
            normalized `gives` map (fmap Right) validUrls
        , testCase "malformed URLs are rejected" $
            (isLeft . parseWebUrl) `gives` map (,True) invalidUrls
        , testCase "whitespace and control characters are rejected" $
            (isLeft . parseWebUrl . ("https://example.com/a" <>) . Text.singleton) `gives` map (,True) (whitespace <> controls)
        , testCase "a URL has at most 8,192 characters, also after the encoding" $
            normalized
                `gives` [ ("https://example.com/" <> Text.replicate 8172 "a", Right ("https://example.com/" <> Text.replicate 8172 "a"))
                        , (Text.replicate 8193 "a", Left UrlTooLong)
                        , ("https://example.com/" <> Text.replicate 1362 "é", Right ("https://example.com/" <> Text.replicate 1362 "%C3%A9"))
                        , ("https://example.com/" <> Text.replicate 1362 "é" <> "a", Left UrlTooLong)
                        ]
        , testProperty "letters, emoji, and escapes are accepted after a usual host" . forAll genUrl $ isRight . parseWebUrl
        , testProperty "an accepted URL is read back unchanged" . checkCoverage . forAll genAnyUrl $ \input ->
            let result = normalized input
             in cover 20 (isRight result) "accepted" $ (result >>= normalized) === result
        , testProperty "the first 500 characters of a URL are its title" . checkCoverage . forAll genAnyUrl $ \input ->
            let result = parseWebUrl input
             in cover 5 (any ((> 500) . Text.length . renderWebUrl) result) "long" $
                    fmap (mkTitle . Text.take 500 . renderWebUrl) result === fmap (Right . urlTitle) result
        ]
  where
    normalized = fmap renderWebUrl . parseWebUrl

validUrls :: [(Text, Text)]
validUrls =
    [ ("https://example.com", "https://example.com")
    , ("HTTP://EXAMPLE.COM:80/a", "http://example.com/a")
    , ("https://Example.COM:00443/", "https://example.com/")
    , ("https://Example.COM./", "https://example.com./")
    , ("https://bücher.example/straße?q=ä#über", "https://xn--bcher-kva.example/stra%C3%9Fe?q=%C3%A4#%C3%BCber")
    , ("https://BU\x308\&CHER.example/", "https://xn--bcher-kva.example/")
    , ("https://b%C3%BCcher.example/", "https://xn--bcher-kva.example/")
    , ("https://faß.de/", "https://xn--fa-hia.de/")
    , ("https://BÜCHER.example/STRAẞE/Ä", "https://xn--bcher-kva.example/STRA%E1%BA%9EE/%C3%84")
    , ("https://example.com/😀", "https://example.com/%F0%9F%98%80")
    , ("http://localhost/", "http://localhost/")
    , ("http://192.168.0.1/", "http://192.168.0.1/")
    , ("http://[::1]:80/", "http://[::1]/")
    , ("https://[2001:DB8::1]/", "https://[2001:db8::1]/")
    , ("https://example.com/a//b/../c?x=1&x=2&q=a+b#part", "https://example.com/a//b/../c?x=1&x=2&q=a+b#part")
    , ("https://example.com/%2f/%FF?x=%26%3d&empty=#%23", "https://example.com/%2f/%FF?x=%26%3d&empty=#%23")
    , ("https://example.com/?#", "https://example.com/?#")
    , ("https://example.com/[a]{b}?c[]=1|2&d=^`#{e}", "https://example.com/%5Ba%5D%7Bb%7D?c%5B%5D=1%7C2&d=%5E%60#%7Be%7D")
    , ("http://[::1]/[a]", "http://[::1]/%5Ba%5D")
    , ("https://example.com?a[]", "https://example.com?a%5B%5D")
    ]

invalidUrls :: [Text]
invalidUrls =
    [ ""
    , "/relative"
    , "//example.com/"
    , "example.com"
    , "ftp://example.com/"
    , "javascript:alert(1)"
    , "https:"
    , "https:/example.com/"
    , "https://"
    , "https:///path"
    , "https://./"
    , "https://user:password@example.com/"
    , "https://@example.com/"
    , "http://example.com:443/"
    , "https://example.com:80/"
    , "https://example.com:8080/"
    , "https://example.com:0/"
    , "https://example.com:/"
    , "https://example.com:65536/"
    , "https://example.com:999999999999999999999999999/"
    , "https://example.com:abc/"
    , "https://example.com/%"
    , "https://example.com/%0"
    , "https://example.com/%gg"
    , "https://example.com/\\path"
    , "https://example.com/<path>"
    , " https://example.com/"
    , "https://a..example/"
    , "https://-host.example/"
    , "https://host-.example/"
    , "https://xn--.example/"
    , "https://😀.example/"
    , "https://a_b.example/"
    , "https://a\x3002\&example/"
    , "https://a\x200d\&b.example/"
    , "https://%FF.example/"
    , "https://%2f.example/"
    , "https://%5c097.example/"
    , "https://[::1/"
    , "https://[not-ipv6]/"
    , "https://[v1.a]/"
    , "https://[::1%25lo]/"
    , "https://[::1][]/"
    , "https://example.com[]/"
    , "https://{a}.example/"
    , "https://a|b.example/"
    , "https://example.com|@example.org/"
    , "https://[a]@example.com/"
    , "https://" <> Text.replicate 64 "a" <> ".example/"
    , "https://" <> Text.intercalate "." (replicate 4 (Text.replicate 63 "a")) <> "/"
    ]

genUrl :: Gen Text
genUrl = do
    host <- elements ["example.com", "bücher.example", "xn--bcher-kva.example", "localhost", "127.0.0.1", "[::1]"]
    scheme <- elements ["http://", "https://"]
    suffix <- Text.concat <$> resize 30 (listOf (elements ["a", "字", "😀", "%2f", "%26", "/", "?", "=", "&", "+"]))
    pure (scheme <> host <> "/" <> suffix <> "#fragment")

genAnyUrl :: Gen Text
genAnyUrl = do
    start <- oneof [("https://" <>) <$> genHost, genUrl]
    count <- frequency [(1, pure 0), (1, chooseInt (400, 600)), (1, chooseInt (4000, 8200))]
    pure (start <> "/" <> Text.replicate count "a")

genHost :: Gen Text
genHost =
    frequency
        [ (8, Text.concat <$> resize 12 (listOf (frequency [(9, elements usual), (1, elements unusual)])))
        , (1, Text.intercalate "." <$> vectorOf 4 ((`Text.replicate` "a") <$> chooseInt (58, 64)))
        , (1, elements ["127.0.0.1", "[::1]", "[2001:db8:1111:2222:3333:4444:5555:6666]"])
        ]
  where
    usual = ["a", "B", "7", "ü", "字", "xn--bcher-kva", "a."]
    unusual = ["-", ".", "_", "%2e", "%41", "%20", "%00", "%C2%AD", "\x200d", "\x3002", "😀", "\\", ":443"]

------------------------------------------------------------------------
-- Parts
------------------------------------------------------------------------

partTests :: TestTree
partTests =
    testGroup
        "Parts"
        [ testCase "the host is the normalized one without the rest of the URL" $
            (fmap urlHost . parseWebUrl) `gives` map (fmap Right) urlHosts
        , testCase "the target is the path and the query, and starts with a slash" $
            (fmap urlTarget . parseWebUrl) `gives` map (fmap Right) urlTargets
        ]

urlHosts :: [(Text, Text)]
urlHosts =
    [ ("https://example.com", "example.com")
    , ("HTTPS://WWW.Example.com:443/a", "www.example.com")
    , ("https://example.com?q=/a", "example.com")
    , ("https://example.com#/a", "example.com")
    , ("https://example.com/a@b:80/https://other.example/", "example.com")
    , ("https://bücher.example/ä", "xn--bcher-kva.example")
    , ("https://example.com./", "example.com.")
    , ("http://[2001:DB8::1]:80/a", "[2001:db8::1]")
    ]

urlTargets :: [(Text, Text)]
urlTargets =
    [ ("https://example.com", "/")
    , ("https://example.com/", "/")
    , ("https://example.com?q=/a", "/?q=/a")
    , ("https://example.com#/a", "/")
    , ("https://example.com/a/../b;c?x=1&y=%0A?/#part?z", "/a/../b;c?x=1&y=%0A?/")
    , ("https://example.com//other.example/ä", "//other.example/%C3%A4")
    , ("http://[2001:db8::1]:80/a", "/a")
    ]

------------------------------------------------------------------------
-- References
------------------------------------------------------------------------

referenceTests :: TestTree
referenceTests =
    testGroup
        "References"
        [ testCase "a valid reference is resolved against a URL" $
            resolved "https://example.com/a/b?q=1#f" `gives` map (fmap Right) references
        , testCase "a valid reference is resolved against a URL without a path" $ do
            resolved "https://example.com" "a" @?= Right "https://example.com/a"
            resolved "https://example.com?q=1" "../a" @?= Right "https://example.com/a"
            resolved "https://example.com" "?q=2" @?= Right "https://example.com?q=2"
        , testCase "a reference that is no valid URL afterward is rejected" $
            resolved "https://example.com/a/b" `gives` map (fmap Left) invalidReferences
        , testCase "a reference and the resolved URL have at most 8,192 characters" $ do
            let path = "/" <> Text.replicate 8172 "a"
            resolved "https://example.com" path @?= Right ("https://example.com" <> path)
            resolved "https://example.com" (path <> "a") @?= Left UrlTooLong
            resolved "https://example.com" (Text.replicate 4097 "./") @?= Left UrlTooLong
        , testProperty "a reference with a scheme doesn’t depend on the other URL" . forAll (oneof [genUrl, genWithoutHost]) $ \reference ->
            resolveReference (valid (parseWebUrl "https://example.org/a/b?q#f")) reference == parseWebUrl reference
        , testProperty "a resolved reference is a valid URL" . checkCoverage . forAll ((,) <$> genUrl <*> genReference) $ \(base, reference) ->
            let result = parseWebUrl base >>= (`resolveReference` reference)
             in cover 5 (isLeft result) "rejected" . cover 10 (isRight result) "accepted" $
                    either (const True) (\url -> parseWebUrl (renderWebUrl url) == Right url) result
        ]
  where
    resolved base reference = renderWebUrl <$> resolveReference (valid (parseWebUrl base)) reference
    genWithoutHost = Text.concat . ("http:" :) <$> resize 8 (listOf (elements ["a", "/", "//", "..", "."]))
    genReference = Text.concat <$> resize 12 (listOf (elements ["a", "é", "/", "//", "..", ".", ":", "?", "#", "@", "%2e", "%", "http:", "https://", "example.com", "[::1]", ":80", "\\", " "]))

references :: [(Text, Text)]
references =
    [ ("", "https://example.com/a/b?q=1")
    , ("c", "https://example.com/a/c")
    , ("c/", "https://example.com/a/c/")
    , ("c//[d]", "https://example.com/a/c//%5Bd%5D")
    , ("[c]/http://[d]", "https://example.com/a/%5Bc%5D/http://%5Bd%5D")
    , ("/c", "https://example.com/c")
    , ("./c/../d", "https://example.com/a/d")
    , ("../../../c", "https://example.com/c")
    , ("?r=2", "https://example.com/a/b?r=2")
    , ("#g", "https://example.com/a/b?q=1#g")
    , ("/c?u=//example.org/", "https://example.com/c?u=//example.org/")
    , ("/c//d", "https://example.com/c//d")
    , ("/%2e%2e/c", "https://example.com/%2e%2e/c")
    , ("/c:d", "https://example.com/c:d")
    , ("/é", "https://example.com/%C3%A9")
    , ("[c]", "https://example.com/a/%5Bc%5D")
    , ("?c[]=d//e|", "https://example.com/a/b?c%5B%5D=d//e%7C")
    , ("//[::1]/[c]", "https://[::1]/%5Bc%5D")
    , ("//example.org", "https://example.org")
    , ("//EXAMPLE.org:443/c", "https://example.org/c")
    , ("//bücher.example/", "https://xn--bcher-kva.example/")
    , ("//[::1]/", "https://[::1]/")
    , ("http://example.org/c", "http://example.org/c")
    , ("http://example.org/c/../d", "http://example.org/c/../d")
    , ("HTTP://example.org:80/c", "http://example.org/c")
    ]

invalidReferences :: [(Text, WebUrlError)]
invalidReferences =
    [ ("ftp://example.org/", UnsupportedScheme)
    , ("javascript:alert(1)", UnsupportedScheme)
    , ("c:d", UnsupportedScheme)
    , ("https:c", InvalidHost)
    , ("https:/c", InvalidHost)
    , ("https:/..//c", InvalidHost)
    , ("//", InvalidHost)
    , ("///c", InvalidHost)
    , ("//a_b.example/", InvalidHost)
    , ("//example.org:80/", NonstandardPort)
    , ("http://example.org:443/", NonstandardPort)
    , ("//example.org:8443/", NonstandardPort)
    , ("//user@example.org/", UserInfoNotAllowed)
    , ("//example.com@example.org/", UserInfoNotAllowed)
    , ("/\\example.org/", InvalidUrlSyntax)
    , ("/c d", InvalidUrlSyntax)
    , (" /c", InvalidUrlSyntax)
    , ("/c\r\n", InvalidUrlSyntax)
    , ("/c\x2028", InvalidUrlSyntax)
    , ("/%", InvalidUrlSyntax)
    ]
