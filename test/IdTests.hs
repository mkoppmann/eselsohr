{- |
Module      : IdTests
Description : The text of identifiers
-}
module IdTests (idTests) where

import Assertions (gives)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Id
import Test.Tasty (TestName, TestTree, testGroup)
import Test.Tasty.HUnit (testCase)
import Test.Tasty.QuickCheck (Gen, checkCoverage, chooseInt, cover, elements, forAll, testProperty, (===))

idTests :: TestTree
idTests =
    testGroup
        "Id"
        [ testsOf "Collections" (fmap renderCollectionId . parseCollectionId)
        , testsOf "Articles" (fmap renderArticleId . parseArticleId)
        , testsOf "Links" (fmap renderCapabilityId . parseCapabilityId)
        ]

testsOf :: TestName -> (Text -> Either IdError Text) -> TestTree
testsOf name readAgain =
    testGroup
        name
        [ testCase "a lowercase UUID of version 4 is accepted unchanged" $
            readAgain `gives` [(input, Right input) | variant <- ["8", "9", "a", "b"], let input = "123e4567-e89b-42d3-" <> variant <> "456-426614174000"]
        , testCase "every other text is rejected" $
            readAgain `gives` [(input, Left InvalidId) | input <- invalidIds]
        , testProperty "a replaced character is accepted only where the format allows it" . checkCoverage . forAll genAlmostId $ \(isId, input) ->
            cover 20 isId "accepted" . cover 20 (not isId) "rejected" $
                readAgain input === if isId then Right input else Left InvalidId
        ]

invalidIds :: [Text]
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

-- | A generated identifier in which one character was replaced, and whether it is still one.
genAlmostId :: Gen (Bool, Text)
genAlmostId = do
    allowed <- traverse (fmap Text.singleton . elements) places
    index <- chooseInt (0, length places - 1)
    replacement <- elements (digits <> digits <> "-gAF \NUL٣")
    let (before, after) = splitAt index allowed
    pure (replacement `elem` places !! index, Text.concat (before <> [Text.singleton replacement] <> drop 1 after))
  where
    digits = ['0' .. '9'] <> ['a' .. 'f']
    places = hex 8 <> ["-"] <> hex 4 <> ["-", "4"] <> hex 3 <> ["-", "89ab"] <> hex 3 <> ["-"] <> hex 12
    hex count = replicate count digits
