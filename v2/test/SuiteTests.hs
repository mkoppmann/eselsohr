{- |
Module      : SuiteTests
Description : Tests for the entry point of the suites

'suiteTests' checks that 'suiteIngredients' fail a tree without tests and a pattern without matches.
Every run of a suite shows that they pass on a selection with tests.
-}
module SuiteTests (suiteTests) where

import Suite (suiteIngredients)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Options (singleOption)
import Test.Tasty.Patterns.Types (Expr (..))
import Test.Tasty.Runners (TestPattern (..), tryIngredients)

suiteTests :: TestTree
suiteTests =
    testGroup
        "Test selection"
        [ testCase "a tree without tests fails" $ run mempty (testGroup "empty" []) >>= (@?= Just False)
        , testCase "a pattern without matches fails" $ run (matching "absent") sample >>= (@?= Just False)
        ]
  where
    run options = sequence . tryIngredients suiteIngredients options
    matching = singleOption . TestPattern . Just . ERE
    sample = testGroup "sample" [testCase "present" $ pure ()]
