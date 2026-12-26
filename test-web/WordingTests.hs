{- |
Module      : WordingTests
Description : Unit tests of the words for the time and the additions left

"SharePageTests" and "LinkPageTests" compare the words for permissions.
-}
module WordingTests (wordingTests) where

import Control.Monad (forM_)
import Data.Time (NominalDiffTime, addUTCTime)
import Eselsohr.Web.Wording (additionsLeft, expiration)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import WebFixtures (day)

wordingTests :: TestTree
wordingTests =
    testGroup
        "Wording"
        [ testCase "the time left is rounded down to days, hours, or minutes" $
            forM_ timesLeft $ \(left, expected) ->
                (left, expiration (addUTCTime (negate left) deadline) deadline) @?= (left, "expires in " <> expected <> ", on 2026-01-08 at 00:00 UTC")
        , testCase "a link has expired from its deadline on" $
            forM_ [0, picosecond, 86400] $ \passed ->
                (passed, expiration (addUTCTime passed deadline) deadline) @?= (passed, "expired on 2026-01-08 at 00:00 UTC")
        , testCase "the additions left are a number until there are none" $
            map additionsLeft [0, 1, 2, 1000] @?= ["This link can’t add any more articles.", "This link can add at most 1 more article.", "This link can add at most 2 more articles.", "This link can add at most 1000 more articles."]
        ]
  where
    deadline = day 7
    picosecond = 0.000000000001 :: NominalDiffTime
    timesLeft =
        [ (36500 * 86400, "36500 days")
        , (2 * 86400, "2 days")
        , (2 * 86400 - picosecond, "1 day")
        , (86400, "1 day")
        , (86400 - picosecond, "23 hours")
        , (2 * 3600, "2 hours")
        , (2 * 3600 - picosecond, "1 hour")
        , (3600, "1 hour")
        , (3600 - picosecond, "59 minutes")
        , (120, "2 minutes")
        , (120 - picosecond, "1 minute")
        , (60, "1 minute")
        , (60 - picosecond, "less than a minute")
        , (picosecond, "less than a minute")
        ]
