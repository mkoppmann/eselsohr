{- |
Module      : Assertions
Description : What the assertions of all test suites share

A failure names the line of the test and not one of this module, because each function has a t'HasCallStack' constraint.
-}
module Assertions (valid, requireRight) where

import GHC.Stack (HasCallStack)
import Test.Tasty.HUnit (assertFailure)

-- | A value that the test wrote itself.
valid :: (HasCallStack, Show e) => Either e a -> a
valid = either (error . show) id

-- | A result of the tested code.
requireRight :: (HasCallStack, Show e) => Either e a -> IO a
requireRight = either (assertFailure . show) pure
