{- |
Module      : ViewTests
Description : Tests of the view of a list, its query, and the neighbors on its page

A table states the view of typical and malformed queries.
Properties over generated queries, views, and collections check that a rendered view is parsed again, that every query gives a possible page number, and that the neighbor of an article takes its place when it leaves the list.
The generated collections have few different creation times, so that many articles share one.
-}
module ViewTests (viewTests) where

import Control.Monad (forM, forM_)
import Data.Char (isAlphaNum, isAscii)
import Data.Maybe (listToMaybe)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Eselsohr.Article (Article (..), ArticleState (..), Tag, mkTag, setReadState)
import Eselsohr.Listing
import Eselsohr.Web.View
import ListingModel (listingOf)
import Network.HTTP.Types (Query, parseQuery)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, arbitrary, choose, conjoin, elements, forAll, forAllShow, listOf, oneof, shuffle, suchThatMap, testProperty, (===))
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
        , testCase "the query after an addition selects the first page of the list and the notice" $
            map renderAdded [OnlyUnread, Everything] @?= ["?added", "?all&added"]
        , testProperty "every query gives a page number that a list can have" . forAll generatedQuery $ \query -> do
            let page = viewPage (parseView query)
            page >= 1 && page <= 1000000
        , testProperty "the neighbor of an article takes its place, or is the new last one, when it leaves the list" . forAllShow collections summary $ \articles ->
            conjoin
                [ (articleId <$> neighbor) === (articleId <$> expected)
                | view <- [unlimited chosen number | chosen <- [minBound .. maxBound], number <- [1 .. listingPages (listed articles (unlimited chosen 1))]]
                , let shown = withNeighbors (listed articles view)
                , (position, (article, neighbor)) <- zip [0 ..] shown
                , position `elem` [0, 1, length shown - 2, length shown - 1]
                , let after = listed (filter ((/= articleId article) . articleId) articles) view
                      remaining = listingArticles after
                      expected = listToMaybe (if listingView after == view then drop position remaining <> reverse remaining else reverse remaining)
                ]
        ]
  where
    listed articles view = listingOf id articles view Nothing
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

tags :: Gen Tag
tags = oneof [elements ["c++ & co", "a=b#c?d%20", "\x1f392", "<br>", "all"], Text.pack <$> arbitrary] `suchThatMap` (either (const Nothing) Just . mkTag)

texts :: Gen SearchText
texts = oneof [elements ["c++ & Co", "a=b#c?d%20", "100%", "\"><script>", "\x1f392", "İ", Text.replicate 100 "é"], Text.pack <$> arbitrary] `suchThatMap` (either (const Nothing) Just . mkSearchText)

-- | Queries of names and values that a view uses, and of similar ones.
generatedQuery :: Gen Query
generatedQuery = listOf ((,) <$> elements ["all", "tag", "search", "page", "added", "PAGE", ""] <*> value)
  where
    value = oneof [pure Nothing, Just <$> elements ["", "0", "-1", "x", "9999999999999999999999"], Just . encodeUtf8 . Text.show <$> choose (1, 5 :: Int)]

-- | Up to 170 articles in no particular order, which were added at three different times.
collections :: Gen [Article]
collections = do
    count <- choose (0, 170)
    articles <- forM [1 .. count] $ \number -> do
        state <- elements [Unread, Read]
        created <- elements (map day [0, 1, 2])
        pure (setReadState state (numberedArticle number)){articleCreatedAt = created}
    shuffle articles

summary :: [Article] -> String
summary articles = show [(articleId article, articleState article, articleCreatedAt article) | article <- articles]
