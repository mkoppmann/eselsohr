{- |
Module      : FetchVisits
Description : Tests of the URLs that a fetch requests

'fetchVisitTests' follow redirects from a submitted URL, up to their limit, to other sites, and to targets that no visit may have.
How a reference resolves to a URL is covered in "Values".
-}
module FetchVisits (fetchVisitTests) where

import Control.Monad (foldM)
import Data.ByteString (ByteString)
import Data.Either (isLeft, isRight)
import Data.Foldable (for_)
import Data.Text (Text)
import Eselsohr.Fetch.Visit
import Eselsohr.WebUrl
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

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
        , testCase "a redirect to an invalid target is refused" $
            for_ invalidTargets $ \target ->
                (target, visited "https://example.com/" [target]) @?= (target, Left InvalidRedirect)
        , testCase "the host of Eselsohr is refused, also in a redirect" $
            for_ ownUrls $ \(url, location) -> do
                (url, visited url []) @?= (url, Left LeadsToOwnHost)
                (location, visited "https://example.com/" [location]) @?= (location, Left LeadsToOwnHost)
        , testCase "a chain of redirects can’t pass through the host of Eselsohr" $
            visited "https://example.com/" ["//example.org/", "//eselsohr.example/", "//example.org/"] @?= Left LeadsToOwnHost
        , testCase "the host of the public origin is refused in every form in which it can be given" $
            for_ ownHosts $ \(own, url) ->
                (own, renderWebUrl . visitUrl <$> startVisit (host own) (valid url)) @?= (own, Left LeadsToOwnHost)
        , testCase "a public origin isn’t taken for its host" $
            for_ ["", "https://eselsohr.example", "http://eselsohr.example/", "eselsohr.example:8443", "[::1]:8080", "[::1"] $ \text ->
                assertBool ("accepted " <> show text) (isLeft (parseOwnHost text))
        , testCase "hosts that only resemble the one of Eselsohr are requested" $
            for_ ["https://www.eselsohr.example/", "https://eselsohr.example.org/", "https://eselsohr/", "https://example.com/eselsohr.example"] $ \url ->
                (url, isRight (visited url [])) @?= (url, True)
        ]

-- | The last URL after a submitted one and redirects to these locations.
visited :: Text -> [ByteString] -> Either VisitRefusal Text
visited url locations = renderWebUrl . visitUrl <$> (startVisit (host "eselsohr.example") (valid url) >>= (`follow` locations))
  where
    follow = foldM followRedirect

valid :: Text -> WebUrl
valid = either (error . show) id . parseWebUrl

host :: Text -> OwnHost
host = either (error . show) id . parseOwnHost

-- | Hosts of a public origin with a URL of the same host.
ownHosts :: [(Text, Text)]
ownHosts =
    [ ("eselsohr.example.", "https://eselsohr.example/b/x")
    , ("Eselsohr.Example", "https://eselsohr.example/b/x")
    , ("bücher.example", "https://xn--bcher-kva.example/b/x")
    , ("[2001:db8::1]", "https://[2001:DB8::1]/b/x")
    ]

-- | URLs of Eselsohr and the same ones in a @Location@ header.
ownUrls :: [(Text, ByteString)]
ownUrls =
    [ ("https://eselsohr.example/b/x", "https://eselsohr.example/b/x")
    , ("http://eselsohr.example/", "http://eselsohr.example/")
    , ("https://ESELSOHR.Example:443", "//ESELSOHR.Example:443")
    , ("https://eselsohr.example./b/x", "//eselsohr.example./b/x")
    , ("https://eselsohr%2Eexample/b/x", "//eselsohr%2Eexample/b/x")
    ]

invalidTargets :: [ByteString]
invalidTargets =
    [ "ftp://example.com/"
    , "file:///etc/passwd"
    , "gopher://example.com/"
    , "http:next"
    , "https://"
    , "//"
    , "//example.com:8080/"
    , "https://example.com:80/"
    , "http://example.com:443/"
    , "//user@example.com/"
    , "//example.com\\@example.org/"
    , "/a b"
    , "/a\r\nHost: example.org"
    , "/a\NUL"
    , "/\xff"
    ]
