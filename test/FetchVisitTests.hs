{- |
Module      : FetchVisitTests
Description : The URLs that a fetch requests
-}
module FetchVisitTests (fetchVisitTests) where

import Assertions (gives, valid)
import Control.Monad (foldM)
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Eselsohr.Fetch.Visit
import Eselsohr.WebUrl
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

fetchVisitTests :: TestTree
fetchVisitTests =
    testGroup
        "Visits of a fetch"
        [ testCase "a submitted URL is requested as it is" $
            visited "https://example.com/a?b=c" [] @?= Right "https://example.com/a?b=c"
        , testCase "each redirect is resolved against the URL that answered with it" $ do
            visited "https://example.com/a/b" ["c"] @?= Right "https://example.com/a/c"
            visited "https://example.com/a/b" ["//www.example.com/d/", "e", "?f"] @?= Right "https://www.example.com/d/e?f"
            visited "http://example.com" ["https://example.com/", "http://example.org/"] @?= Right "http://example.org/"
        , testCase "five redirects are followed, and no sixth one" $ do
            visited "https://example.com/" (replicate 5 "/next") @?= Right "https://example.com/next"
            visited "https://example.com/" (replicate 6 "/next") @?= Left TooManyRedirects
            visited "https://example.com/" (replicate 5 "/next" <> ["ftp://example.com/"]) @?= Left TooManyRedirects
        , -- The last two are about the bytes of the header, and WebUrlTests has the other references that are no valid URL.
          testCase "a redirect to an invalid target is refused" $
            (visited "https://example.com/" . pure) `gives` map (,Left InvalidRedirect) ["ftp://example.com/", "/\xff", "/a\r\nb"]
        , ownHostTests
        ]

ownHostTests :: TestTree
ownHostTests =
    testGroup
        "The host of Eselsohr"
        [ testCase "it is refused at the start, as the target of a redirect, and in the middle of a chain" $ do
            (`visited` []) `gives` [(url, Left LeadsToOwnHost) | url <- ownUrls]
            (visited "https://example.com/" . pure . encodeUtf8) `gives` [(location, Left LeadsToOwnHost) | location <- ownUrls <> ["//ESELSOHR.Example:443", "//eselsohr%2Eexample/b/x"]]
            visited "https://example.com/" ["//example.org/", "//eselsohr.example/", "//example.org/"] @?= Left LeadsToOwnHost
        , testCase "it is refused in every form in which the public origin can name it" $
            for_ ownHosts $ \(own, url) ->
                (own, renderWebUrl . visitUrl <$> startVisit (host own) (valid (parseWebUrl url))) @?= (own, Left LeadsToOwnHost)
        , testCase "a public origin isn’t taken for its host" $
            (isLeft . parseOwnHost) `gives` map (,True) ["", "https://eselsohr.example", "http://eselsohr.example/", "eselsohr.example:8443", "[::1]:8080", "[::1"]
        , testCase "a host that only resembles it is requested" $
            (`visited` []) `gives` [(url, Right url) | url <- ["https://www.eselsohr.example/", "https://eselsohr.example.org/", "https://eselsohr/", "https://example.com/eselsohr.example"]]
        ]
  where
    ownUrls = ["https://eselsohr.example/b/x", "http://eselsohr.example/", "https://ESELSOHR.Example:443", "https://eselsohr.example./b/x", "https://eselsohr%2Eexample/b/x"]
    ownHosts =
        [ ("eselsohr.example.", "https://eselsohr.example/b/x")
        , ("Eselsohr.Example", "https://eselsohr.example/b/x")
        , ("bücher.example", "https://xn--bcher-kva.example/b/x")
        , ("[2001:db8::1]", "https://[2001:DB8::1]/b/x")
        ]

-- | The URL that is requested after redirects to these locations.
visited :: Text -> [ByteString] -> Either VisitRefusal Text
visited url locations = renderWebUrl . visitUrl <$> (startVisit (host "eselsohr.example") (valid (parseWebUrl url)) >>= (`follow` locations))
  where
    follow = foldM followRedirect

host :: Text -> OwnHost
host = valid . parseOwnHost
