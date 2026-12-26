{- |
Module      : Values
Description : Identifier, title, tag, URL, lifetime, and opening value validation tests
-}
module Values (valueTests) where

import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Data.Char (chr)
import Data.Either (isLeft, isRight)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article
import Eselsohr.Id
import Eselsohr.Link (AdditionLimitError (..), LifetimeError (..), LinkNameError (..), OpeningValue (..), OpeningValueError (..), mkAdditionLimit, mkLifetime, mkLinkName, parseOpeningValue, renderLinkName, renderOpeningValue)
import Eselsohr.Listing (mkSearchText, renderSearchText)
import Eselsohr.WebUrl
import Test.Tasty (TestTree, localOption, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.QuickCheck
    ( Gen
    , QuickCheckTests (..)
    , arbitrary
    , checkCoverage
    , chooseInt
    , cover
    , elements
    , forAll
    , frequency
    , listOf
    , oneof
    , resize
    , testProperty
    , vectorOf
    , (===)
    )

valueTests :: TestTree
valueTests = localOption (QuickCheckTests 500) $ testGroup "Values" [idTests, titleTests, tagTests, searchTests, urlTests, lifetimeTests, additionLimitTests, linkNameTests, openingValueTests]

------------------------------------------------------------------------
-- IDs
------------------------------------------------------------------------

idTests :: TestTree
idTests = testGroup "IDs" $ map checkKind kinds
  where
    kinds =
        [ ("collection", fmap renderCollectionId . parseCollectionId)
        , ("article", fmap renderArticleId . parseArticleId)
        , ("capability", fmap renderCapabilityId . parseCapabilityId)
        ]
    checkKind (name, parseRender) =
        testGroup
            name
            [ testCase "all standard variant bits" $
                mapM_ (\v -> let input = "123e4567-e89b-42d3-" <> v <> "456-426614174000" in parseRender input @?= Right input) ["8", "9", "a", "b"]
            , testCase "reject malformed or noncanonical IDs" $
                mapM_ (\input -> parseRender input @?= Left InvalidId) invalidIds
            , testProperty "generated UUIDv4 round-trips" . forAll genId $ \input -> parseRender input === Right input
            , testProperty "arbitrary text is rejected or renders unchanged" . forAll genInput $ \input ->
                either (const True) (== input) (parseRender input)
            ]
    invalidIds =
        [ ""
        , "123e4567-e89b-42d3-a456-42661417400"
        , "123e4567-e89b-42d3-a456-4266141740000"
        , "123E4567-E89B-42D3-A456-426614174000"
        , "123e4567_e89b-42d3-a456-426614174000"
        , "123e4567-e89b-42d3-a456-42661417400g"
        , "123e4567-e89b-12d3-a456-426614174000"
        , "123e4567-e89b-72d3-a456-426614174000"
        , "123e4567-e89b-42d3-7456-426614174000"
        , "123e4567-e89b-42d3-c456-426614174000"
        , "00000000-0000-0000-0000-000000000000"
        , " 123e4567-e89b-42d3-a456-426614174000"
        , "123e4567-e89b-42d3-a456-426614174000\n"
        , Text.replicate 9000 "a"
        ]

------------------------------------------------------------------------
-- Title
------------------------------------------------------------------------

titleTests :: TestTree
titleTests =
    testGroup
        "Title"
        [ testCase "empty" $ mkTitle "" @?= Left EmptyTitle
        , testCase "whitespace only" $ mkTitle (Text.pack unicodeWhitespace) @?= Left EmptyTitle
        , testCase "normalize every Unicode whitespace character" $
            mapM_ (\c -> (renderTitle <$> mkTitle ("  a" <> Text.singleton c <> "b  ")) @?= Right "a b") unicodeWhitespace
        , testCase "collapse runs" $ (renderTitle <$> mkTitle " \ta\n\r  b \x85\x2028 c\x2029 ") @?= Right "a b c"
        , testCase "reject other control characters" $
            mapM_ (\c -> mkTitle ("a" <> Text.singleton c <> "b") @?= Left InvalidTitleCharacter) otherControls
        , testCase "preserve case, combining marks, and format characters" $
            (renderTitle <$> mkTitle "E\x301\x200b") @?= Right "E\x301\x200b"
        , testCase "reject text without a visible character" $
            mapM_ (\input -> (input, mkTitle (Text.pack input)) @?= (input, Left EmptyTitle)) (invisible : "\x200b \x3164" : " \x2060\n" : map pure invisible)
        , testCase "accept an invisible character beside a visible one" $
            mapM_ ((\input -> (renderTitle <$> mkTitle input) @?= Right input) . Text.snoc "a") invisible
        , testCase "500 Unicode code points" $
            (renderTitle <$> mkTitle (Text.replicate 500 "😀")) @?= Right (Text.replicate 500 "😀")
        , testCase "501 Unicode code points" $ mkTitle (Text.replicate 501 "😀") @?= Left TitleTooLong
        , testCase "raw input boundary" $
            (renderTitle <$> mkTitle (Text.replicate 3596 " " <> Text.replicate 500 "a")) @?= Right (Text.replicate 500 "a")
        , testCase "oversized raw input" $ mkTitle (Text.replicate 4097 " ") @?= Left TitleInputTooLong
        , testProperty "generated titles round-trip" . forAll genTitle $ \input ->
            case mkTitle input of
                Left _ -> False
                Right title -> mkTitle (renderTitle title) == Right title
        , testProperty "arbitrary input is rejected or normalizes idempotently" . forAll genInput $ \input ->
            case mkTitle input of
                Left _ -> True
                Right title -> mkTitle (renderTitle title) == Right title && Text.length (renderTitle title) <= 500
        ]
  where
    -- The first and last character of each range.
    invisible = "\xad\x34f\x61c\x115f\x1160\x17b4\x17b5\x180b\x180f\x200b\x200f\x202a\x202e\x2060\x206f\x2800\x3164\xfe00\xfe0f\xfeff\xffa0\xfff0\xfffb\x1bca0\x1bca3\x1d173\x1d17a\xe0000\xe0fff"
    otherControls = filter (`notElem` unicodeWhitespace) $ map chr ([0 .. 31] ++ [127 .. 159])

------------------------------------------------------------------------
-- Tags
------------------------------------------------------------------------

tagTests :: TestTree
tagTests =
    testGroup
        "Tags"
        [ testCase "read several tags" $ do
            rendered "Security,  functional  programming,,security" @?= Right "functional programming, security"
            (map renderTag . tagList <$> parseTags "b,a , B") @?= Right ["a", "b"]
        , testCase "empty places give no tags" $
            mapM_ (\input -> (input, parseTags input) @?= (input, Right noTags)) ["", " ", ",", " ,\t, \n", "\x200b,\x3164"]
        , testCase "letters beyond ASCII become lower case" $
            rendered "Über, STRAẞE, Σ" @?= Right "straße, über, σ"
        , testCase "one tag" $ do
            (renderTag <$> mkTag "  Functional \t Programming ") @?= Right "functional programming"
            mkTag " " @?= Left EmptyTag
            mkTag "one, two" @?= Left InvalidTag
        , testCase "50 Unicode code points" $
            (renderTag <$> mkTag (Text.replicate 50 "😀")) @?= Right (Text.replicate 50 "😀")
        , testCase "51 Unicode code points" $ mkTag (Text.replicate 51 "😀") @?= Left InvalidTag
        , testCase "the length counts in lower case" $
            -- The capital letter with a dot becomes two code points.
            map (mkTag . (`Text.replicate` "İ")) [25, 26] @?= [Right (fixture (mkTag (Text.replicate 25 "i\x307"))), Left InvalidTag]
        , testCase "one invalid tag rejects the whole text" $
            mapM_ (\input -> (input, parseTags input) @?= (input, Left InvalidTag)) ["good, a\0b", "good, a\x85\&b\x7f", "good, " <> Text.replicate 51 "a"]
        , testCase "10 different tags" $ do
            let numbers count = Text.intercalate "," (map Text.show [1 .. count :: Int])
            (length . tagList <$> parseTags (numbers 10 <> ",1,2,3")) @?= Right 10
            parseTags (numbers 11) @?= Left TooManyTags
        , testCase "raw input boundary" $ do
            rendered (Text.replicate 4095 "," <> "a") @?= Right "a"
            parseTags (Text.replicate 4096 "," <> "a") @?= Left TagInputTooLong
        , testProperty "rendered tags are read back unchanged" . forAll genTags $ \input ->
            checkCoverage $ case parseTags input of
                Left _ -> cover 5 True "rejected" True
                Right tags ->
                    let contents = map renderTag (tagList tags)
                     in cover 40 (length contents > 1) "several tags" $
                            parseTags (renderTags tags) == Right tags
                                && map mkTag contents == map Right (tagList tags)
                                && length contents <= 10
                                && all (\tag -> Text.length tag <= 50 && Text.toLower tag == tag && Text.all (/= ',') tag) contents
        , testCase "a tag in lower case keeps its form, whatever its letters were" $ do
            let changed = [text | text <- map Text.singleton [minBound .. maxBound], Text.toLower text /= text]
            assertBool "no letter changes" (length changed > 1000)
            mapM_ (\text -> (text, mkTag text >>= mkTag . renderTag) @?= (text, mkTag text)) changed
        ]
  where
    rendered = fmap renderTags . parseTags
    fixture = either (error . show) id

------------------------------------------------------------------------
-- Searched texts
------------------------------------------------------------------------

searchTests :: TestTree
searchTests =
    testGroup
        "Searched text"
        [ testCase "whitespace is normalized like that of a title" $
            searched " \tÜber \x2003 Straßen\n" @?= Right "Über Straßen"
        , testCase "a text that no title can have is none" $
            mapM_ (\input -> assertBool (show input) (isLeft (searched input))) ["", " ", Text.pack unicodeWhitespace, "\x200b\x3164", "a\0b", "a\x7f"]
        , testCase "only the first 100 code points count" $ do
            map (searched . (`Text.replicate` "😀")) [100, 101, 5000] @?= replicate 3 (Right (Text.replicate 100 "😀"))
            searched (Text.replicate 99 "a" <> " b") @?= Right (Text.replicate 99 "a")
            searched (Text.replicate 100 " " <> "a") @?= Left EmptyTitle
        , testProperty "a rendered text is read back unchanged" . forAll genTitle $ \input ->
            let text = searched input in (text >>= searched) === text
        ]
  where
    searched = fmap renderSearchText . mkSearchText

------------------------------------------------------------------------
-- WebUrl
------------------------------------------------------------------------

urlTests :: TestTree
urlTests =
    testGroup
        "WebUrl"
        [ testGroup "accepted" $
            [ testCase (Text.unpack input) $ (renderWebUrl <$> parseWebUrl input) @?= Right expected
            | (input, expected) <- validUrls
            ]
        , testCase "the host is the normalized one without the rest of the URL" $
            mapM_ (\(input, host) -> (input, urlHost <$> parseWebUrl input) @?= (input, Right host)) urlHosts
        , testProperty "the first 500 characters of every URL are a title" . checkCoverage . forAll genAnyUrl $ \input ->
            let result = parseWebUrl input
             in cover 20 (isRight result) "accepted" . cover 5 (either (const False) ((> 500) . Text.length . renderWebUrl) result) "long" $
                    either (const True) (\url -> mkTitle (Text.take 500 (renderWebUrl url)) == Right (urlTitle url)) result
        , testCase "the target is the path and the query, and starts with a slash" $
            mapM_ (\(input, target) -> (input, urlTarget <$> parseWebUrl input) @?= (input, Right target)) urlTargets
        , testCase "reject malformed URLs" $
            mapM_ (\input -> assertBool ("accepted " ++ show input) (isLeft (parseWebUrl input))) invalidUrls
        , testCase "reject literal whitespace and controls"
            . mapM_ (\c -> assertBool ("accepted character " ++ show c) (isLeft (parseWebUrl ("https://example.com/a" <> Text.singleton c))))
            $ unicodeWhitespace ++ map chr ([0 .. 31] ++ [127 .. 159])
        , testCase "input length boundary" $
            let input = "https://example.com/" <> Text.replicate (8192 - 20) "a"
             in (renderWebUrl <$> parseWebUrl input) @?= Right input
        , testCase "oversized input" $
            (renderWebUrl <$> parseWebUrl (Text.replicate 8193 "a")) @?= Left UrlTooLong
        , testCase "encoded length boundary" $
            let input = "https://example.com/" <> Text.replicate 1362 "é"
                expected = "https://example.com/" <> Text.replicate 1362 "%C3%A9"
             in (renderWebUrl <$> parseWebUrl input) @?= Right expected
        , testCase "oversized encoded output" $
            (renderWebUrl <$> parseWebUrl ("https://example.com/" <> Text.replicate 1363 "é")) @?= Left UrlTooLong
        , testProperty "generated URLs round-trip" . forAll genUrl $ \input ->
            case parseWebUrl input of
                Left _ -> False
                Right url -> parseWebUrl (renderWebUrl url) == Right url
        , testProperty "arbitrary input is rejected or round-trips" . forAll genInput $ \input ->
            case parseWebUrl input of
                Left _ -> True
                Right url -> parseWebUrl (renderWebUrl url) == Right url
        , referenceTests
        ]

referenceTests :: TestTree
referenceTests =
    testGroup
        "references"
        [ testCase "resolved" $
            mapM_ (\(reference, expected) -> (reference, resolved "https://example.com/a/b?q=1#f" reference) @?= (reference, Right expected)) references
        , testCase "resolved against a URL without a path" $ do
            resolved "https://example.com" "a" @?= Right "https://example.com/a"
            resolved "https://example.com?q=1" "../a" @?= Right "https://example.com/a"
            resolved "https://example.com" "?q=2" @?= Right "https://example.com?q=2"
        , testCase "rejected" $
            mapM_ (\(reference, problem) -> (reference, resolved "https://example.com/a/b" reference) @?= (reference, Left problem)) invalidReferences
        , testCase "input length boundary" $ do
            let path = "/" <> Text.replicate 8172 "a"
            resolved "https://example.com" path @?= Right ("https://example.com" <> path)
            resolved "https://example.com" (path <> "a") @?= Left UrlTooLong
            resolved "https://example.com" (Text.replicate 4097 "./") @?= Left UrlTooLong
        , testProperty "a reference with a scheme doesn’t depend on the other URL" . forAll (oneof [genUrl, genWithoutHost]) $ \input ->
            case parseWebUrl "https://example.org/a/b?q#f" of
                Left _ -> False
                Right base -> resolveReference base input == parseWebUrl input
        , testProperty "a generated reference is rejected or resolves to a valid URL" . checkCoverage . forAll ((,) <$> genUrl <*> genReference) $ \(base, reference) ->
            let result = parseWebUrl base >>= (`resolveReference` reference)
             in cover 5 (isLeft result) "rejected" . cover 10 (isRight result) "resolved" $
                    either (const True) (\url -> parseWebUrl (renderWebUrl url) == Right url) result
        ]
  where
    resolved base reference = renderWebUrl <$> (parseWebUrl base >>= (`resolveReference` reference))
    genWithoutHost = Text.concat . ("http:" :) <$> resize 8 (listOf (elements ["a", "/", "//", "..", "."]))
    genReference = Text.concat <$> resize 12 (listOf (elements ["a", "é", "/", "//", "..", ".", ":", "?", "#", "@", "%2e", "%", "http:", "https://", "example.com", "[::1]", ":80", "\\", " "]))

------------------------------------------------------------------------
-- Lifetime
------------------------------------------------------------------------

lifetimeTests :: TestTree
lifetimeTests =
    testGroup
        "Lifetime"
        [ testCase "accept 1 to 36,500 days" $ mapM_ (\days -> assertBool (show days) (isRight (mkLifetime days))) [1, 2, 36499, 36500]
        , testCase "reject fewer or more days" $
            mapM_ (\days -> (days, mkLifetime days) @?= (days, Left InvalidLifetime)) [-1, 0, 36501, 2 ^ (64 :: Int) + 1]
        ]

------------------------------------------------------------------------
-- Limit of additions
------------------------------------------------------------------------

additionLimitTests :: TestTree
additionLimitTests =
    testGroup
        "Limit of additions"
        [ testCase "accept 1 to 1,000 articles" $ mapM_ (\count -> assertBool (show count) (isRight (mkAdditionLimit count))) [1, 2, 999, 1000]
        , testCase "reject fewer or more articles" $
            mapM_ (\count -> (count, mkAdditionLimit count) @?= (count, Left InvalidAdditionLimit)) [-1, 0, 1001, 2 ^ (64 :: Int) + 1]
        ]

------------------------------------------------------------------------
-- Names of links
------------------------------------------------------------------------

linkNameTests :: TestTree
linkNameTests =
    testGroup
        "Link name"
        [ testCase "accept up to 100 characters after joining spaces" $ do
            let hundred = Text.replicate 100 "😀"
            forM_ [("Phone", "Phone"), ("  Book \t club\n", "Book club"), (hundred, hundred), (" " <> hundred <> " ", hundred), (Text.replicate 50 "a  ", Text.stripEnd (Text.replicate 50 "a "))] $ \(input, name) ->
                (renderLinkName <$> mkLinkName input) @?= Right name
        , testCase "reject names without a visible character, with control characters, or with more characters" $ do
            mapM_ (\input -> mkLinkName input @?= Left EmptyLinkName) ["", " ", "\x85", "\x200b"]
            mapM_ (\input -> mkLinkName input @?= Left InvalidLinkName) ["a\NUL", "\NUL", Text.replicate 101 "a", Text.replicate 5000 " "]
        ]

------------------------------------------------------------------------
-- Values that open one-time links
------------------------------------------------------------------------

openingValueTests :: TestTree
openingValueTests =
    testGroup
        "Opening value"
        [ testCase "32 bytes are 64 lowercase hexadecimal digits" $ do
            let bytes = ByteString.pack ([0 .. 15] <> [0xf0 .. 0xff])
                digits = "000102030405060708090a0b0c0d0e0ff0f1f2f3f4f5f6f7f8f9fafbfcfdfeff"
            renderOpeningValue (OpeningValue bytes) @?= digits
            (openingBytes <$> parseOpeningValue digits) @?= Right bytes
        , testCase "reject other lengths, digits, and forms" $
            forM_ ["", Text.replicate 62 "a", Text.replicate 63 "a", Text.replicate 65 "a", Text.replicate 66 "a", Text.replicate 1000000 "a", Text.replicate 64 "A", "0x" <> Text.replicate 62 "a", Text.replicate 63 "a" <> "g", Text.replicate 63 "a" <> "\n", Text.replicate 64 "٠", Text.replicate 64 "ａ"] $ \input ->
                (openingBytes <$> parseOpeningValue input) @?= Left InvalidOpeningValue
        , testProperty "arbitrary bytes round-trip" . forAll (ByteString.pack <$> vectorOf 32 arbitrary) $ \bytes ->
            (openingBytes <$> parseOpeningValue (renderOpeningValue (OpeningValue bytes))) === Right bytes
        ]

------------------------------------------------------------------------
-- Test inputs
------------------------------------------------------------------------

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
    , "https://" <> Text.replicate 64 "a" <> ".example/"
    , "https://" <> Text.intercalate "." (replicate 4 (Text.replicate 63 "a")) <> "/"
    ]

references :: [(Text, Text)]
references =
    [ ("", "https://example.com/a/b?q=1")
    , ("c", "https://example.com/a/c")
    , ("c/", "https://example.com/a/c/")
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

unicodeWhitespace :: [Char]
unicodeWhitespace = map chr $ [9 .. 13] ++ [32, 133, 160, 5760] ++ [8192 .. 8202] ++ [8232, 8233, 8239, 8287, 12288]

genId :: Gen Text
genId = Text.intercalate "-" <$> sequence [hex 8, hex 4, ("4" <>) <$> hex 3, (<>) <$> elements ["8", "9", "a", "b"] <*> hex 3, hex 12]
  where
    hex n = Text.pack <$> vectorOf n (elements (['0' .. '9'] ++ ['a' .. 'f']))

genTitle :: Gen Text
genTitle = do
    count <- chooseInt (1, 250)
    words' <- vectorOf count (elements ["a", "字", "😀"])
    space <- Text.singleton <$> elements unicodeWhitespace
    pure (space <> Text.intercalate space words' <> space)

genTags :: Gen Text
genTags = do
    count <- chooseInt (0, 13)
    separator <- elements [",", ", ", " , ", ",,"]
    Text.intercalate separator <$> vectorOf count tag
  where
    tag = do
        size <- frequency [(20, chooseInt (1, 8)), (1, pure 60)]
        Text.concat <$> vectorOf size (elements ["a", "B", "Ä", "ß", "İ", "Σ", "字", "😀", " "])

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
        [ (8, Text.concat <$> resize 12 (listOf (frequency [(9, elements valid), (1, elements unusual)])))
        , (1, Text.intercalate "." <$> vectorOf 4 ((`Text.replicate` "a") <$> chooseInt (58, 64)))
        , (1, elements ["127.0.0.1", "[::1]", "[2001:db8:1111:2222:3333:4444:5555:6666]"])
        ]
  where
    valid = ["a", "B", "7", "ü", "字", "xn--bcher-kva", "a."]
    unusual = ["-", ".", "_", "%2e", "%41", "%20", "%00", "%C2%AD", "\x200d", "\x3002", "😀", "\\", ":443"]

genInput :: Gen Text
genInput = do
    count <- chooseInt (0, 9000)
    Text.pack <$> vectorOf count (chr <$> chooseInt (0, 0x10ffff))
