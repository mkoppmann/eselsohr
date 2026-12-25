{- |
Module      : Main
Description : Domain and policy test suite entry point

The Tasty suite combines the package version check with tests for validated values, article edits, files with bookmarks, grant inclusion, delegation, ancestry, operation policy, and the addresses, URLs, and titles of a fetch, with external consumer checks of the Store interface, and with checks of the entry point that all suites share.
Each test module contributes its own test group.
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
