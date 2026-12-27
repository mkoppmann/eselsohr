{- |
Module      : WordingTests
Description : Unit tests of the words for the time and the additions left

"SharePageTests" and "NewLinkPageTests" compare the words for permissions.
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
        [ testCase "the time left is an upper limit in days, hours, or minutes" $
            forM_ timesLeft $ \(left, expected) ->
                (left, expiration (addUTCTime (negate left) deadline) deadline) @?= (left, "expires within " <> expected <> ", on 2026-01-08 at 00:00 UTC")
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
        , (7 * 86400, "7 days")
        , (7 * 86400 - 1, "7 days")
        , (6 * 86400, "6 days")
        , (2 * 86400 + 1, "3 days")
        , (2 * 86400, "48 hours")
        , (86400, "24 hours")
        , (86400 - 3600, "23 hours")
        , (2 * 3600 + 1, "3 hours")
        , (2 * 3600, "120 minutes")
        , (60 + 1, "2 minutes")
        , (60, "a minute")
        , (picosecond, "a minute")
        ]
