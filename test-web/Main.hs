{- |
Module      : Main
Description : Web interface test suite entry point

The suite runs one test at a time, whatever @-j@ says, because some tests redirect standard error of the whole process, which would also catch the output of tests that run at the same time.
-}
module Main (main) where

import AdditionTests (additionTests)
import BearerPageTests (bearerPageTests)
import ConfigTests (configTests)
import DeletionFormTests (deletionFormTests)
import DeletionPageTests (deletionPageTests)
import EditFormTests (editFormTests)
import FeedTests (feedTests)
import FlowTests (flowTests)
import FormTests (formTests)
import HtmlTests (htmlTests)
import LinksPageTests (linksPageTests)
import ListTests (listTests)
import NewLinkPageTests (newLinkPageTests)
import OfferTests (offerTests)
import OpeningPageTests (openingPageTests)
import RouteTests (routeTests)
import ServerTests (serverTests)
import SharePageTests (sharePageTests)
import StructureTests (structureTests)
import StyleTests (styleTests)
import Suite (suiteMain)
import Test.Tasty (localOption, testGroup)
import Test.Tasty.Runners (NumThreads (..))
import TransferTests (transferTests)
import UnixSocketTests (unixSocketTests)
import ViewTests (viewTests)
import WordingTests (wordingTests)

main :: IO ()
main = suiteMain . localOption (NumThreads 1) $ testGroup "Web" [configTests, routeTests, htmlTests, styleTests, viewTests, wordingTests, formTests, offerTests, structureTests, bearerPageTests, listTests, feedTests, additionTests, editFormTests, deletionFormTests, sharePageTests, newLinkPageTests, linksPageTests, deletionPageTests, openingPageTests, transferTests, flowTests, serverTests, unixSocketTests]
