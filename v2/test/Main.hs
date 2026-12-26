{- |
Module      : Main
Description : Domain and policy test suite entry point
-}
module Main (main) where

import Articles (articleTests)
import Attenuation (attenuationTests)
import Authorization (authorizationTests)
import BookmarkFiles (bookmarkFileTests)
import Capabilities (capabilityTests)
import Chains (chainTests)
import Eselsohr.Version (version)
import FetchAddresses (fetchAddressTests)
import FetchTitles (fetchTitleTests)
import FetchVisits (fetchVisitTests)
import StoreInterface (storeInterfaceTests)
import Suite (suiteMain)
import SuiteTests (suiteTests)
import Test.Tasty (testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Values (valueTests)

main :: IO ()
main = suiteMain $ testGroup "Eselsohr" [testCase "package version" (version @?= "0.1.0.0"), valueTests, articleTests, bookmarkFileTests, capabilityTests, attenuationTests, chainTests, authorizationTests, fetchAddressTests, fetchVisitTests, fetchTitleTests, storeInterfaceTests, suiteTests]
