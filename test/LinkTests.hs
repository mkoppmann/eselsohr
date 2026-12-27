{- |
Module      : LinkTests
Description : What somebody may enter for a new link, and the values that open one-time links

"AuthorizationTests" has the tests of the grants that such requests propose.
-}
module LinkTests (linkTests) where

import Assertions (gives)
import Data.ByteString qualified as ByteString
import Data.Either (isRight)
import Data.Text qualified as Text
import Eselsohr.Link
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (arbitrary, forAll, testProperty, vectorOf, (===))

linkTests :: TestTree
linkTests =
    testGroup
        "Link"
        [ testCase "a lifetime has 1 to 36,500 days" $
            (isRight . mkLifetime) `gives` [(-1, False), (0, False), (1, True), (2, True), (36499, True), (36500, True), (36501, False), (2 ^ (64 :: Int) + 1, False)]
        , testCase "a limit of additions has 1 to 1,000 articles" $
            (isRight . mkAdditionLimit) `gives` [(-1, False), (0, False), (1, True), (2, True), (999, True), (1000, True), (1001, False), (2 ^ (64 :: Int) + 1, False)]
        , testCase "a name is normalized like a title, and has at most 100 characters" $
            (fmap renderLinkName . mkLinkName)
                `gives` [ ("  Book \t club\n", Right "Book club")
                        , (Text.replicate 50 "a  ", Right (Text.replicate 49 "a " <> "a"))
                        , (" " <> Text.replicate 100 "😀" <> " ", Right (Text.replicate 100 "😀"))
                        , (Text.replicate 101 "😀", Left InvalidLinkName)
                        , (Text.replicate 5000 " ", Left InvalidLinkName)
                        , ("a\NUL", Left InvalidLinkName)
                        , ("", Left EmptyLinkName)
                        , ("\x85", Left EmptyLinkName)
                        , ("\x200b", Left EmptyLinkName)
                        ]
        , openingValueTests
        ]

openingValueTests :: TestTree
openingValueTests =
    testGroup
        "Opening values"
        [ testCase "32 bytes are 64 lowercase hexadecimal digits" $ do
            let bytes = ByteString.pack ([0 .. 15] <> [0xf0 .. 0xff])
                digits = "000102030405060708090a0b0c0d0e0ff0f1f2f3f4f5f6f7f8f9fafbfcfdfeff"
            renderOpeningValue (OpeningValue bytes) @?= digits
            (openingBytes <$> parseOpeningValue digits) @?= Right bytes
        , testCase "every other text is rejected" $
            (fmap openingBytes . parseOpeningValue) `gives` [(input, Left InvalidOpeningValue) | input <- invalidValues]
        , testProperty "an opening value is read back unchanged" . forAll (ByteString.pack <$> vectorOf 32 arbitrary) $ \bytes ->
            (openingBytes <$> parseOpeningValue (renderOpeningValue (OpeningValue bytes))) === Right bytes
        ]
  where
    invalidValues =
        map (`Text.replicate` "a") [0, 62, 63, 65, 66, 1000000]
            <> map (Text.replicate 64) ["A", "٠", "ａ"]
            <> map (Text.replicate 63 "a" <>) ["g", "\n"]
            <> ["0x" <> Text.replicate 62 "a"]
