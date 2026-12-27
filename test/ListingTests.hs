{- |
Module      : ListingTests
Description : Tests of searched texts and of the neighbors on a page

The tests of the storage and of the web pages compare the pages of the lists with "ListingModel".
-}
module ListingTests (listingTests) where

import Assertions (gives)
import Characters (whitespace)
import Data.Either (isRight)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Eselsohr.Article (TitleError (..))
import Eselsohr.Listing (Filter (..), Listing (..), Sizes (..), mkSearchText, renderSearchText, unlimited, withNeighbors)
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
        , testCase "a holder continues at the next article of the whole list, or at the previous one of the last" $
            (\(before, articles, after) -> withNeighbors (page before articles after))
                `gives` [ ((Nothing, [1, 2, 3], Nothing), [(1, Just 2), (2, Just 3), (3, Just 2)])
                        , ((Just 0, [1, 2, 3], Just 4), [(1, Just 2), (2, Just 3), (3, Just 4)])
                        , ((Just 0, [1], Nothing), [(1, Just 0)])
                        , ((Just 0, [1, 2], Nothing), [(1, Just 2), (2, Just 1)])
                        , ((Nothing, [1], Nothing), [(1, Nothing)])
                        , ((Nothing, [], Nothing), [])
                        ]
        ]
  where
    page :: Maybe Int -> [Int] -> Maybe Int -> Listing Int
    page before articles after = Listing{listingView = unlimited Everything 1, listingSizes = Sizes 0 0, listingTotal = 0, listingTags = Set.empty, listingBefore = before, listingArticles = articles, listingAfter = after, listingFound = Nothing}
    normalized = fmap renderSearchText . mkSearchText
