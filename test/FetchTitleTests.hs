{- |
Module      : FetchTitleTests
Description : The search for the title of a page
-}
module FetchTitleTests (fetchTitleTests) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Either (isRight)
import Data.Foldable (for_)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Eselsohr.Article (mkTitle, renderTitle)
import Eselsohr.Fetch.Title
import GHC.Stack (HasCallStack)
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Test.Tasty.QuickCheck
    ( Gen
    , checkCoverage
    , cover
    , elements
    , forAll
    , listOf
    , oneof
    , property
    , testProperty
    , (===)
    )

fetchTitleTests :: TestTree
fetchTitleTests =
    testGroup
        "Titles of a fetch"
        [ testCase "the first title of a page is found" $ do
            "<!DOCTYPE html>\n<html lang=\"en\"><head><meta charset=\"utf-8\"><title>First</title></head><body><h1>Heading</h1></body></html>" `hasTitle` "First"
            "<title>First</title><title>Second</title>" `hasTitle` "First"
            "<?xml version=\"1.0\"?><html xmlns=\"http://www.w3.org/1999/xhtml\"><head><title>First</title></head></html>" `hasTitle` "First"
            "<p>1 < 2 <3 << </ p><body><title>First</title>" `hasTitle` "First"
        , testCase "a tag is recognized in each form that HTML allows" $
            for_ startTags $ \start ->
                for_ endTags $ \end ->
                    (start <> "First" <> end) `hasTitle` "First"
        , testCase "the text of a title contains no tags, but can look like some" $ do
            "<title>The <b> element</b></title>" `hasTitle` "The <b> element</b>"
            "<title></titles></ title></</title>" `hasTitle` "</titles></ title></"
            "<title>1 <</title>" `hasTitle` "1 <"
            "<title><!--</title>-->" `hasTitle` "<!--"
        , testCase "other titles than the one of the page are skipped" $
            for_ others $ \other -> do
                (other <> "<title>First</title>") `hasTitle` "First"
                hasNone other
        , testCase "a page without a complete title has none" $
            for_ incompletePages hasNone
        , testCase "references to characters are replaced" $
            for_ references $ \(written, text) ->
                ("<title>a" <> written <> "b</title>") `hasTitle` ("a" <> text <> "b")
        , testCase "anything else after an ampersand stays as it is" $
            for_ notReferences $ \written ->
                ("<title>a" <> encodeUtf8 written <> "b</title>") `hasTitle` ("a" <> written <> "b")
        , testCase "a replaced reference starts no other one" $
            "<title>&amp;lt; &#38;lt; &#x26;amp;</title>" `hasTitle` "&lt; &lt; &amp;"
        , testCase "a title is read as UTF-8, whatever the page declares" $ do
            "<meta charset=iso-8859-1><title>Gr\xc3\xbc\xc3\x9f\&e</title>" `hasTitle` "Grüße"
            "\xef\xbb\xbf<title>First</title>" `hasTitle` "First"
            for_ ["<title>Gr\xfc\xdf\&e</title>", "<title>\xed\xa0\x80</title>", "<\0t\0i\0t\0l\0e\0>\0a\0<\0/\0t\0i\0t\0l\0e\0>\0"] hasNone
        , testCase "bytes in another encoding outside of the title don’t matter" $
            "<meta name=author content=J\xfcrgen><title>First</title>\xff" `hasTitle` "First"
        , testCase "the rules for the title of an article apply" $ do
            "<title>\n  First\r\n\tand&nbsp;&#10;second&#x2003; </title>" `hasTitle` "First and second"
            ("<title>" <> Char8.replicate 500 'a' <> "</title>") `hasTitle` Text.replicate 500 "a"
            for_ ["", " &nbsp;", "&#8203;", "&#0;", "a&#7;b", "a\0b", "a&#x81;b", Char8.replicate 501 'a', Char8.replicate 20000 ' ' <> "a"] $ \text ->
                hasNone ("<title>" <> text <> "</title>")
        , testCase "a title with thousands of references can have 16 KiB" $ do
            let title number = "<title>" <> Char8.concat (replicate number "&nbsp;") <> "abcd</title>"
            title 2730 `hasTitle` "abcd"
            hasNone (title 2731)
        , testProperty "a title with escaped characters is found in every page" . forAll ((,,) <$> listOf (elements harmless) <*> genTitle <*> listOf (elements fragments)) $ \(before, title, after) ->
            (renderTitle <$> pageTitle (Char8.concat before <> "<title>" <> encodeUtf8 (escape title) <> "</title>" <> Char8.concat after)) === either (const Nothing) (Just . renderTitle) (mkTitle title)
        , testProperty "a title that is found in any page follows the rules for articles" . checkCoverage . forAll (Char8.concat <$> listOf (elements (fragments <> harmless))) $ \page ->
            let found = pageTitle page
             in cover 10 (isJust found) "title" . property $ all (isRight . mkTitle . renderTitle) found
        , -- A search that starts again at each of these places would take minutes.
          localOption (mkTimeout 10000000) . testCase "the time doesn’t grow faster than the page" $
            for_ endless $ \(start, part) ->
                hasNone (start <> Char8.concat (replicate (1048576 `div` Char8.length part) part))
        ]

hasTitle :: (HasCallStack) => ByteString -> Text -> Assertion
hasTitle page expected = (page, renderTitle <$> pageTitle page) @?= (page, Just expected)

hasNone :: (HasCallStack) => ByteString -> Assertion
hasNone page = (Char8.take 100 page, renderTitle <$> pageTitle page) @?= (Char8.take 100 page, Nothing)

startTags :: [ByteString]
startTags =
    [ "<title>"
    , "<TITLE>"
    , "<Title\n>"
    , "<title/ >"
    , "<title lang=en>"
    , "<title a='>' b=\">\" c = '\"' d>"
    , "<title a=b\"c>"
    , "<title a=b=\"c>"
    , "<title \"a>"
    , "<title a=>"
    , "<title =a>"
    , "<title =\">"
    ]

endTags :: [ByteString]
endTags =
    [ "</title>"
    , "</TITLE>"
    , "</title >"
    , "</title\t>"
    , "</title/>"
    , "</title a=\"b\">"
    , "</title "
    ]

incompletePages :: [ByteString]
incompletePages =
    [ ""
    , "First"
    , "<title"
    , "<title>"
    , "<title>First"
    , "<title>First</title"
    , "<titles>First</titles>"
    , "<title a=\">First</title>"
    , "<!-- <title>First</title>"
    , "<script><title>First</title>"
    , "<title></title><title>Second</title>"
    , "<"
    , "</"
    , "<!"
    , "<!-"
    , "<!--"
    , "<a"
    , "<a b"
    , "<a b="
    , "<a b='"
    ]

-- | Parts of a page that contain a title, but not the one of the page.
others :: [ByteString]
others =
    [ "<!-- <title>No</title> -->"
    , "<!-- a > b --><!--> --><!---->"
    , "<!-->"
    , "<meta content=\"> <title>No</title>\">"
    , "<meta content='> <title>No</title>'>"
    , "<meta content = \"it's > <title>No</title>\" / >"
    , "<meta content\n=\f'> <title>No</title>'>"
    , "<meta content\r=\r'> <title>No</title>'>"
    , "<meta \fcontent='> <title>No</title>'>"
    , "</p a=\"> <title>No</title>\">"
    , "<!a <title>"
    , "<?a <title>"
    , "</ <title>"
    , "<script>document.write(\"<title>No</title>\")</script>"
    , "<SCRIPT type=\"text/template\">'</scripts><title>No</title></SCRIPT >"
    , "<script a='</script>'>if (a < b) c = \"<!--\";</script>"
    , "<style>a::before { content: '<title>No</title>' }</style>"
    , "<svg viewBox=\"0 0 1 1\"><title>No</title><path d=\"\"/></svg>"
    , "<svg><svg><title>No</title></svg><title>No</title></svg>"
    , "<svg><!-- </svg> --><title>No</title></svg></svg>"
    , "<textarea><title>No</title></textarea>"
    , "<template><title>No</title></template>"
    , "<svg><title>No</title></SVG>"
    , "<template><TEMPLATE></template ><title>No</title></template>"
    , "<noscript><title>No</title></noscript>"
    , "<iframe><title>No</title></iframe>"
    , "<xmp><title>No</title></xmp>"
    , "<noembed><title>No</title></noembed>"
    , "<noframes><title>No</title></noframes>"
    ]

references :: [(ByteString, Text)]
references =
    [ ("&amp;", "&")
    , ("&lt;", "<")
    , ("&gt;", ">")
    , ("&quot;", "\"")
    , ("&apos;", "'")
    , ("&iexcl;", "¡")
    , ("&laquo;", "«")
    , ("&iquest;", "¿")
    , ("&Agrave;", "À")
    , ("&Auml;", "Ä")
    , ("&times;", "×")
    , ("&szlig;", "ß")
    , ("&eacute;", "é")
    , ("&divide;", "÷")
    , ("&yuml;", "ÿ")
    , ("&ndash;", "–")
    , ("&reg;&macr;", "®¯")
    , ("&sup2;&sup3;", "²³")
    , ("&lsquo;&rsquo;&sbquo;", "‘’‚")
    , ("&ldquo;&rdquo;&bdquo;", "“”„")
    , ("&lsaquo;&rsaquo;", "‹›")
    , ("&bull;", "•")
    , ("&hellip;", "…")
    , ("&trade;", "™")
    , ("&euro;", "€")
    , ("&#65;", "A")
    , ("&#0065;", "A")
    , ("&#x41;", "A")
    , ("&#X41;", "A")
    , ("&#x1f40e;", "🐎")
    , ("&#x1F40E;", "🐎")
    , ("&#x10FFFD;", "\x10FFFD")
    , ("&#x10FFFF;", "\x10FFFF")
    , ("&#xd800;", "\xFFFD")
    , -- The numbers of Windows-1252, which old pages use.
      ("&#128;&#130;&#140;", "€‚Œ")
    , ("&#145;&#146;&#147;&#148;&#x95;&#x96;&#x97;", "‘’“”•–—")
    , ("&#153;&#159;", "™Ÿ")
    ]

notReferences :: [Text]
notReferences =
    [ "&"
    , "&&"
    , "& "
    , "&;"
    , "&amp"
    , "&AMP;"
    , "&unknown;"
    , "&#;"
    , "&#x;"
    , "&#xg;"
    , "&#x0x41;"
    , "&#1a;"
    , "&#-1;"
    , "&#1114112;"
    , "&#x110000;"
    , "&#18446744073709551681;"
    , "&a#b;"
    , "&uuml&uuml"
    ]

genTitle :: Gen Text
genTitle = Text.pack <$> listOf (oneof [elements ['a' .. 'z'], elements "<>&;#\"'/! \n\xA0", elements "äß–日🐎\x200B\x202E"])

escape :: Text -> Text
escape = Text.concatMap $ \c -> if c `elem` ['a' .. 'z'] then Text.singleton c else "&#" <> Text.pack (show (fromEnum c)) <> ";"

harmless :: [ByteString]
harmless = others <> ["<html>", "<HEAD a>", "</p>", "text", "&amp;", "< ", " ", "<3", "\xff", "<br/>", "<a b=\"'\">", "<?php ?>"]

fragments :: [ByteString]
fragments = ["<title>", "</title>", "<title", "</", "<!--", "-->", "\"", "'", "=", ">", "<svg>", "</svg>", "<template>", "</script", "<script>", "&", "&#", ";", "a", " ", "\xc3", "\xa4", "/"]

endless :: [(ByteString, ByteString)]
endless =
    [ ("", "<")
    , ("", "<a ")
    , ("", "<!--")
    , ("", "<!-->")
    , ("", "<a b=\"")
    , ("", "<title")
    , ("", "<svg></svg>")
    , ("", "<svg>")
    , ("<a ", "a=")
    , ("<script>", "</")
    , ("<script>", "</script")
    , ("<title>", "</titl")
    , ("<title>", "&")
    , ("<title>&#", "1")
    ]
