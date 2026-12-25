{- |
Module      : Main
Description : Web interface test suite entry point

The Tasty suite checks configuration parsing and loading, the route table and fixed pages, the stylesheet and its place in the policy, the view of a list, the pure bearer page and its structure, the bearer page, both lists and their pages, the add form, the edit forms, the deletion form, the page with the forms for links, requests for links, and the page that deletes the collection through the whole application with real collections, flows that take each request from the page before, the application and Warp settings over real local connections, the Unix socket, and the built executable.

It runs one test at a time, whatever @-j@ says, because some tests redirect standard error of the whole process, which would also catch the output of tests that run at the same time.
-}
module Main (main) where

import AdditionTests (additionTests)
import BearerPageTests (bearerPageTests, deletionFormTests, editFormTests, listTests)
import ConfigTests (configTests)
import DeletionPageTests (deletionPageTests)
import ExecutableTests (executableTests)
import FlowTests (flowTests)
import LinkPageTests (linkPageTests)
import LinksPageTests (linksPageTests)
import PageTests (pageTests)
import RouteTests (routeTests)
import ServerTests (serverTests)
import SharePageTests (sharePageTests)
import StructureTests (structureTests)
import StyleTests (styleTests)
import Suite (suiteMain)
import Test.Tasty (localOption, testGroup)
import Test.Tasty.Runners (NumThreads (..))
import UnixSocketTests (unixSocketTests)
import ViewTests (viewTests)
import WordingTests (wordingTests)

main :: IO ()
main = suiteMain . localOption (NumThreads 1) $ testGroup "Web" [configTests, routeTests, styleTests, viewTests, wordingTests, pageTests, structureTests, bearerPageTests, listTests, additionTests, editFormTests, deletionFormTests, sharePageTests, linkPageTests, linksPageTests, deletionPageTests, flowTests, serverTests, unixSocketTests, executableTests]
