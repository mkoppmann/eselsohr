{- |
Module      : Assertions
Description : What the assertions of all test suites share

A failure names the line of the test and not one of this module, because each function has a t'HasCallStack' constraint.
-}
module Assertions (gives, requireRight, valid) where

import Data.Foldable (for_)
import GHC.Stack (HasCallStack)
import Test.Tasty.HUnit (Assertion, assertFailure, (@?=))

{- | Compare a function with a table of inputs and results. A failure shows the input.

> negate `gives` [(1, -1), (0, 0)]
-}
gives :: (HasCallStack, Show a, Eq a, Show b, Eq b) => (a -> b) -> [(a, b)] -> Assertion
gives function table = for_ table $ \(input, result) -> (input, function input) @?= (input, result)

infix 1 `gives`

-- | A result of the tested code.
requireRight :: (HasCallStack, Show e) => Either e a -> IO a
requireRight = either (assertFailure . show) pure

-- | A value that the test wrote itself.
valid :: (HasCallStack, Show e) => Either e a -> a
valid = either (error . show) id
