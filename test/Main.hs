{- |
Module      : Main
Description : Entry point of the tests for the domain and the policy
-}
module Main (main) where

import ArticleTests (articleTests)
import AuthorizationTests (authorizationTests)
import BookmarkFileTests (bookmarkFileTests)
import CapabilityTests (capabilityTests)
import FetchAddressTests (fetchAddressTests)
import FetchTitleTests (fetchTitleTests)
import FetchVisitTests (fetchVisitTests)
import IdTests (idTests)
import LinkTests (linkTests)
import ListingTests (listingTests)
import Suite (suiteMain)
import SuiteTests (suiteTests)
import Test.Tasty (testGroup)
import WebUrlTests (webUrlTests)

main :: IO ()
main =
    suiteMain $
        testGroup
            "Eselsohr"
            [ idTests
            , webUrlTests
            , articleTests
            , listingTests
            , bookmarkFileTests
            , capabilityTests
            , linkTests
            , authorizationTests
            , fetchAddressTests
            , fetchVisitTests
            , fetchTitleTests
            , suiteTests
            ]
