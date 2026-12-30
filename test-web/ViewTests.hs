{- |
Module      : ViewTests
Description : Tests of the queries of a view
-}
module ViewTests (viewTests) where

import Assertions (gives, valid)
import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.Char (isAlphaNum, isAscii)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Eselsohr.Article (Article (..), Tag, mkTag)
import Eselsohr.Id (CapabilityId, parseCapabilityId)
import Eselsohr.Link (mkLinkName)
import Eselsohr.Listing
import Eselsohr.Web.Form (AddInput (..))
import Eselsohr.Web.View
import Network.HTTP.Types (Query, parseQuery)
import RenderedPages
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, arbitrary, choose, elements, forAll, listOf, oneof, suchThatMap, testProperty, (===))
import WebFixtures

viewTests :: TestTree
viewTests =
    testGroup
        "Views"
        [ testCase "the query of a view" . forM_ queries $ \(query, view) ->
            (query, parseView (parseQuery query)) @?= (query, view)
        , testProperty "parsing a rendered view returns it" . forAll views $ \view ->
            parseView (parseQuery (encodeUtf8 (renderView view))) === view
        , testProperty "a rendered view consists of the characters that a query can contain" . forAll views $ \view ->
            Text.all (\character -> isAscii character && isAlphaNum character || character `elem` ("?&=%-._~" :: String)) (renderView view)
        , testProperty "parsing the query of the page with the forms for links returns the view and the article" . forAll ((,) <$> views <*> elements (Nothing : map (Just . articleId . numberedArticle) [1, 2])) $ \(view, article) -> do
            let query = parseQuery (encodeUtf8 (renderShared view article))
            (parseView query, parseShared query) === (view, Just <$> article)
        , testCase "a query that names no article is told apart from one without the parameter" $ do
            map (parseShared . parseQuery) ["", "?all&page=2", "?Article=1"] @?= [Nothing, Nothing, Nothing]
            map (parseShared . parseQuery) ["?article", "?article=", "?article=collection", "?article=%FF", "?article=123E4567-E89B-42D3-A456-426614174002", "?article=&article=123e4567-e89b-42d3-a456-426614174002"] @?= replicate 6 (Just Nothing)
        , testProperty "parsing the query of the list of links after a revocation returns its page and the notice" . forAll ((,) <$> choose (1, 1000) <*> revocations) $ \(page, revoked) -> do
            let query = parseQuery (encodeUtf8 (renderLinksQuery (Just revoked) page))
            (viewPage (parseView query), parseRevoked query) === (page, Just revoked)
        , testCase "a query names the revoked link by its identifier, and an unusable name or next link counts as a missing one" $
            (parseRevoked . parseQuery)
                `gives` [ ("?page=2&name=Anna&next=" <> one, Nothing)
                        , ("?revoked", Nothing)
                        , ("?revoked=Anna", Nothing)
                        , ("?revoked=" <> one, Just (Revoked (link one) Nothing Nothing))
                        , ("?name=+&next=collection&revoked=" <> one, Just (Revoked (link one) Nothing Nothing))
                        , ("?name=%FF&next=123E4567-E89B-42D3-A456-426614174002&revoked=" <> one, Just (Revoked (link one) Nothing Nothing))
                        , ("?next=" <> two <> "&revoked=" <> one <> "&name=" <> encodeUtf8 (Text.replicate 101 "x"), Just (Revoked (link one) Nothing (Just (link two))))
                        ]
        , testCase "a query with a URL fills the add form, maybe with a title" $
            (parseProposed . parseQuery)
                `gives` [ ("?all&title=Title", Nothing)
                        , ("?url&title=Title", Nothing)
                        , ("?url=%FF&title=Title", Nothing)
                        , ("?url=", Just (AddInput "" ""))
                        , ("?url=https%3A%2F%2Fexample.org%2F%3Fa%3D1%26title%3D2%25%2B%23%C3%BC&title=+One+%26%20two", Just (AddInput "https://example.org/?a=1&title=2%+#ü" " One & two"))
                        , ("?all&url=https://example.org/?a=1&title=%FF&url=other", Just (AddInput "https://example.org/?a=1" ""))
                        ]
        , testCase "the query after an addition selects the first page of the list and the notice" $
            map renderAdded [OnlyUnread, Everything] @?= ["?added", "?all&added"]
        , testCase "the queries after a redirect give a notice, and no others do" $
            map (parseNotices . parseQuery . encodeUtf8) [renderAdded Everything, renderOpened, "?opened&added", renderView (unlimited Everything 2)] @?= [[ArticleSubmitted], [LinkOpened], [ArticleSubmitted, LinkOpened], []]
        , testProperty "every query gives a page number that a list can have" . forAll generatedQuery $ \query -> do
            let page = viewPage (parseView query)
            page >= 1 && page <= 1000000
        ]
  where
    queries =
        [ ("", unlimited OnlyUnread 1)
        , ("?all", unlimited Everything 1)
        , ("?all=", unlimited Everything 1)
        , ("?all=false&all", unlimited Everything 1)
        , ("?All&ALL=1", unlimited OnlyUnread 1)
        , ("?page=2", unlimited OnlyUnread 2)
        , ("?page=2&all", unlimited Everything 2)
        , ("?page=2&page=3", unlimited OnlyUnread 2)
        , ("?page=x&page=3", unlimited OnlyUnread 1)
        , ("?page&page=3", unlimited OnlyUnread 1)
        , ("?page=007", unlimited OnlyUnread 7)
        , ("?p%61ge=%32", unlimited OnlyUnread 2)
        , ("?added&utm_source=all&all&fbclid=page%3D3&page=4", unlimited Everything 4)
        , ("?page=18446744073709551617", unlimited OnlyUnread 1000000)
        , ("?tag=haskell", tagged OnlyUnread "haskell" 1)
        , ("?page=2&tag=Long++Reads%20&all", tagged Everything "long reads" 2)
        , ("?tag=c%2B%2B%26all%3D%23&tag=other", tagged OnlyUnread "c++&all=#" 1)
        , ("?tag=" <> encodeUtf8 (Text.replicate 50 "x"), tagged OnlyUnread (Text.replicate 50 "x") 1)
        , ("?search=+Long++Reads%20&search=other&page=2", View OnlyUnread (search "Long Reads") 2)
        , ("?search=c%2B%2B%26all%3D%23%25&all", View Everything (search "c++&all=#%") 1)
        , ("?search=" <> encodeUtf8 (Text.replicate 101 "x"), View OnlyUnread (search (Text.replicate 100 "x")) 1)
        , ("?all=&search=%C3%BCber&tag=haskell", View Everything (search "über"){limitTag = limitTag (only "haskell")} 1)
        ]
            <> [("?page=" <> malformed, unlimited OnlyUnread 1) | malformed <- ["", "0", "-1", "%2B2", "+2", "2.0", "2x", "0x2", "1e3", "%D9%A2", "%FF", "2%00"]]
            <> [("?search" <> malformed, unlimited OnlyUnread 1) | malformed <- ["", "=", "=+", "=&search=haskell", "=%FF", "=a%00", "=%E2%80%8B", "=" <> encodeUtf8 (Text.replicate 100 "+") <> "x"]]
            <> [("?tag" <> malformed, unlimited OnlyUnread 1) | malformed <- ["", "=", "=+", "=&tag=haskell", "=a,b", "=%FF", "=%00", "=" <> encodeUtf8 (Text.replicate 51 "x")]]
    tagged chosen = View chosen . only

------------------------------------------------------------------------
-- Generators
------------------------------------------------------------------------

views :: Gen View
views = View <$> elements [minBound .. maxBound] <*> (Limits <$> oneof [pure Nothing, Just <$> tags] <*> oneof [pure Nothing, Just <$> texts]) <*> choose (1, 1000)

revocations :: Gen Revoked
revocations = Revoked <$> links <*> oneof [pure Nothing, Just <$> names] <*> oneof [pure Nothing, Just <$> links]
  where
    links = elements (map link [one, two])
    names = oneof [elements ["c++ & co", "a=b#c?d%20", "\x1f392", "<br>", Text.replicate 100 "é"], Text.pack <$> arbitrary] `suchThatMap` (either (const Nothing) Just . mkLinkName)

-- | The identifiers of two links.
one, two :: ByteString
one = "123e4567-e89b-42d3-a456-426614174001"
two = "123e4567-e89b-42d3-a456-426614174002"

link :: ByteString -> CapabilityId
link = valid . parseCapabilityId . decodeLatin1

tags :: Gen Tag
tags = oneof [elements ["c++ & co", "a=b#c?d%20", "\x1f392", "<br>", "all"], Text.pack <$> arbitrary] `suchThatMap` (either (const Nothing) Just . mkTag)

texts :: Gen SearchText
texts = oneof [elements ["c++ & Co", "a=b#c?d%20", "100%", "\"><script>", "\x1f392", "İ", Text.replicate 100 "é"], Text.pack <$> arbitrary] `suchThatMap` (either (const Nothing) Just . mkSearchText)

generatedQuery :: Gen Query
generatedQuery = listOf ((,) <$> elements ["all", "tag", "search", "page", "added", "PAGE", ""] <*> value)
  where
    value = oneof [pure Nothing, Just <$> elements ["", "0", "-1", "x", "9999999999999999999999"], Just . encodeUtf8 . Text.show <$> choose (1, 5 :: Int)]
