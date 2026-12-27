{- |
Module      : HtmlTests
Description : Tests of the frame that all pages share
-}
module HtmlTests (htmlTests) where

import Control.Monad (forM_)
import Data.ByteString.Lazy qualified as LazyByteString
import Eselsohr.Web.FixedPage (renderFixedPage)
import Holders
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (testCase)
import WebFixtures

htmlTests :: TestTree
htmlTests = testCase "every page is a complete document for the width of the screen, without scripts" . withOwner $ \owner -> do
    bearerPage <- exchangeBody <$> open owner

    forM_ (bearerPage : map (LazyByteString.toStrict . renderFixedPage) [minBound .. maxBound]) $ \html -> do
        mapM_ (assertContains html) ["<!DOCTYPE HTML><html lang=\"en\">", "<meta charset=\"utf-8\">", "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">", "<header>Eselsohr</header>"]
        assertMissing html "<script"
