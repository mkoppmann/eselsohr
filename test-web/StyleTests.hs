{- |
Module      : StyleTests
Description : Tests of the stylesheet, its contrast, and the policy that allows it

The tests read the colors of both schemes and the rules that use them from the stylesheet, as browsers do, and compute the contrast as WCAG 2.2 defines it.
A text color counts against the plain background color of its own rule, or else of the page, and borders and outlines count against the page.
The tests see neither a color that an element inherits from another rule nor a gradient, so those need a look in a browser.

They also expect the whole content security policy, so that it can’t allow anything except the style element of the pages.
-}
module StyleTests (styleTests) where

import Control.Monad (forM_)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString (ByteString)
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Char (digitToInt, isHexDigit)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Eselsohr.Web.FixedPage (renderFixedPage)
import Eselsohr.Web.Server (securityHeaders)
import Eselsohr.Web.Style
import Holders
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import WebFixtures

styleTests :: TestTree
styleTests =
    testGroup
        "Stylesheet"
        [ testCase "text, borders, and the focus stand out in both schemes" $ do
            -- The rest says nothing about colors that a rule no longer sets.
            [selector | (selector, _, _, _) <- pairs, selector `elem` ["body", ":focus-visible"]] @?= ["body", ":focus-visible"]
            forM_ [(scheme, pair) | scheme <- [light, dark], pair <- pairs] $ \(scheme, pair@(_, color, background, least)) -> do
                actual <- contrast <$> luminance scheme color <*> luminance scheme background
                assertBool (show pair <> " has a contrast of " <> show actual) (actual >= least)
        , testCase "the page is light by default and dark for a system that prefers it" $ do
            brighter <- sequence [(>) <$> luminance scheme "--back" <*> luminance scheme "--text" | scheme <- [light, dark]]
            brighter @?= [True, False]
        , testCase "every custom property of a rule has a value in both schemes" $
            [name | name <- variables stylesheet, any (null . lookup name) [light, dark]] @?= []
        , testCase "a tag is an inline block, and a line of tags can end after a comma, but not before it" $ do
            lookup "bdi" rules @?= Just [("display", "inline-block"), ("max-width", "100%"), ("vertical-align", "bottom"), ("white-space", "normal")]
            [(selector, value) | (selector, declarations) <- rules, Just value <- [lookup "white-space" declarations]] @?= [("time", "nowrap"), (".tags span", "nowrap"), ("bdi", "normal")]
        , testCase "the blocks around titles, tags, and the names of links cut off what leaves them" $
            ["li", "li a", ".error a", "h2[dir]", "p[dir]", "bdi"] `allHave` [("overflow", "clip")]
        , testCase "titles and the names of links have room for ordinary accents" $
            ["li a", ".error a", ".notice a", "h2[dir]"] `allHave` [("display", "block"), ("padding", ".1875rem 0")]
        , testCase "a select contains what it paints, so that a long tag stays within the page" $
            ["select"] `allHave` [("contain", "paint")]
        , testCase "it names no other resource" $
            [text | text <- ["url(", "@import", "src(", "image-set("], text `Text.isInfixOf` Text.toLower stylesheet] @?= []
        , testCase "the policy allows the style element of every page and nothing else" . withOwner $ \owner -> do
            store owner [numberedArticle 1]
            bearerPage <- exchangeBody <$> open owner

            forM_ (bearerPage : fixedPages) $ \html -> do
                style <- onlyStyle html
                let policy = "default-src 'none'; style-src 'sha256-" <> Base64.encode (SHA256.hash style) <> "'; base-uri 'none'; form-action 'self'; frame-ancestors 'none'"
                lookup "Content-Security-Policy" securityHeaders @?= Just policy
                assertMissing html "style="
        ]
  where
    fixedPages = map (LazyByteString.toStrict . renderFixedPage) [minBound .. maxBound]
    light = declarationsOf ":root"
    dark = declarationsOf "@media (prefers-color-scheme: dark) { :root"
    declarationsOf selector = fromMaybe [] (lookup selector rules)

onlyStyle :: ByteString -> IO ByteString
onlyStyle html = case Text.splitOn "<style" (decodeUtf8 html) of
    [_, rest] | Just content <- Text.stripPrefix ">" rest -> pure (encodeUtf8 (fst (Text.breakOn "</style>" content)))
    parts -> assertFailure ("found " <> show (length parts - 1) <> " style elements")

------------------------------------------------------------------------
-- Rules
------------------------------------------------------------------------

-- | The rules with their declarations; the selector of a nested rule starts with the one around it.
rules :: [(Text, [(Text, Text)])]
rules =
    [ (Text.unwords (Text.words (Text.dropEnd 1 selector)), mapMaybe declaration (Text.splitOn ";" body))
    | (selector, body) <- map (Text.breakOnEnd "{") (Text.splitOn "}" stylesheet)
    , not (Text.null selector)
    ]
  where
    declaration text = case Text.breakOn ":" text of
        (_, "") -> Nothing
        (name, value) -> Just (Text.strip name, Text.strip (Text.drop 1 value))

-- | Each selector has these declarations, however the stylesheet groups its rules.
allHave :: [Text] -> [(Text, Text)] -> Assertion
allHave selectors expected = [(selector, declaration) | selector <- selectors, declaration <- expected, declaration `notElem` declared selector] @?= []
  where
    declared selector = [declaration | (group, declarations) <- rules, selector `elem` Text.splitOn ", " group, declaration <- declarations]

-- | The selector of each rule with a color, this color, the one behind it, and the least contrast that the page-design spec allows.
pairs :: [(Text, Text, Text, Double)]
pairs =
    [ (selector, color, background, least)
    | (selector, declarations) <- rules
    , (name, value) <- declarations
    , (background, least) <-
        [(plain (lookup "background" declarations), 4.5) | name == "color"]
            <> [("--back", 3) | any (`Text.isPrefixOf` name) ["border", "outline"]]
    , color <- variables value
    ]
  where
    plain = \case
        Just value | [color] <- variables value, value == "var(" <> color <> ")" -> color
        _ -> "--back"

variables :: Text -> [Text]
variables = map (Text.takeWhile (/= ')')) . drop 1 . Text.splitOn "var("

------------------------------------------------------------------------
-- Contrast
------------------------------------------------------------------------

contrast :: Double -> Double -> Double
contrast a b = (max a b + 0.05) / (min a b + 0.05)

-- | The relative luminance of a color such as @#fff@ or @#1a1a1a@.
luminance :: [(Text, Text)] -> Text -> IO Double
luminance scheme name = case Text.unpack <$> lookup name scheme of
    Just ('#' : digits) | all isHexDigit digits, Just channels <- split (map digitToInt digits) -> pure (sum (zipWith (*) [0.2126, 0.7152, 0.0722] (map linear channels)))
    value -> assertFailure (Text.unpack name <> " is not a color: " <> show value)
  where
    split = \case
        [r, g, b] -> Just [17 * r, 17 * g, 17 * b]
        [r, r', g, g', b, b'] -> Just [16 * r + r', 16 * g + g', 16 * b + b']
        _ -> Nothing
    linear channel
        | value <= 0.04045 = value / 12.92
        | otherwise = ((value + 0.055) / 1.055) ** 2.4
      where
        value = fromIntegral channel / 255
