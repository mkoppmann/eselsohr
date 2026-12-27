{- |
Module      : ListingTests
Description : Searched texts

The tests of the storage and of the web pages compare the pages of the lists with "ListingModel".
-}
module ListingTests (listingTests) where

import Assertions (gives)
import Characters (whitespace)
import Data.Either (isRight)
import Data.Text qualified as Text
import Eselsohr.Article (TitleError (..))
import Eselsohr.Listing (mkSearchText, renderSearchText)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)
import Test.Tasty.QuickCheck (checkCoverage, cover, elements, forAll, listOf, resize, testProperty, (===))

listingTests :: TestTree
listingTests =
    testGroup
        "Listing"
        [ testCase "a searched text is normalized like a title" $
            normalized
                `gives` [ (" \tÜber \x2003 Straßen\n", Right "Über Straßen")
                        , ("", Left EmptyTitle)
                        , (Text.pack whitespace, Left EmptyTitle)
                        , ("\x200b\x3164", Left EmptyTitle)
                        , ("a\0b", Left InvalidTitleCharacter)
                        , ("a\x7f", Left InvalidTitleCharacter)
                        ]
        , testCase "only the first 100 characters of a searched text count" $
            normalized
                `gives` [ (Text.replicate 100 "😀", Right (Text.replicate 100 "😀"))
                        , (Text.replicate 101 "😀", Right (Text.replicate 100 "😀"))
                        , (Text.replicate 5000 "😀", Right (Text.replicate 100 "😀"))
                        , (Text.replicate 99 "a" <> " b", Right (Text.replicate 99 "a"))
                        , (Text.replicate 100 " " <> "a", Left EmptyTitle)
                        ]
        , testProperty "a searched text is read back unchanged" . checkCoverage . forAll (Text.pack <$> resize 200 (listOf (elements "a😀 \n\x200b"))) $ \input ->
            cover 30 (isRight (normalized input) && Text.length input > 100) "long" $ (normalized input >>= normalized) === normalized input
        ]
  where
    normalized = fmap renderSearchText . mkSearchText
