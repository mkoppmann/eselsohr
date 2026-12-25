{- |
Module      : ViewTests
Description : Tests of the view of a list, its query, and its pages

A table states the view of typical and malformed queries.
Properties over generated queries, views, and collections check that every query gives an existing page, that a rendered view is parsed again, that the pages of a list contain each of its articles once and in order, and that the neighbor of an article takes its place when it leaves the list.
The generated collections have few different creation times, so that many articles share one.
-}
module ViewTests (viewTests) where

import Control.Monad (forM, forM_)
import Data.List (sortBy)
import Data.Maybe (listToMaybe)
import Data.Ord (Down (..), comparing)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Eselsohr.Article (Article (..), ArticleState (..), setReadState)
import Eselsohr.Id (ArticleId)
import Eselsohr.Store (Revised (..), Revision (..))
import Eselsohr.Web.View
import Network.HTTP.Types (Query, parseQuery)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, checkCoverage, choose, conjoin, cover, elements, forAll, forAllShow, listOf, oneof, shuffle, testProperty, (===))
import WebFixtures

viewTests :: TestTree
viewTests =
    testGroup
        "Views"
        [ testCase "the query of a view" . forM_ queries $ \(query, view) ->
            (query, parseView (parseQuery query)) @?= (query, view)
        , testProperty "parsing a rendered view returns it" . forAll views $ \view ->
            parseView (parseQuery (encodeUtf8 (renderView view))) === view
        , testCase "the query after an addition selects the first page of the list and the notice" $
            map renderAdded [OnlyUnread, Everything] @?= ["?added", "?all&added"]
        , testProperty "every query gives an existing page" . forAll generatedQuery $ \query -> forAllShow collections summary $ \articles -> do
            let view = parseView query
                listing = cutList view articles
                number = viewPage (listingView listing)
            (viewFilter (listingView listing), number >= 1, number <= listingPages listing, null (listingArticles listing))
                === (viewFilter view, True, True, null (contained (viewFilter view) articles))
        , testProperty "the pages of a list contain each of its articles once and in order" . checkCoverage . forAllShow collections summary $ \articles ->
            cover 30 (length articles > 100) "three pages or more" . conjoin $
                [ (identifiers (concat pages), all ((== 50) . length) (init pages), length (last pages) <= 50)
                    === (identifiers (newestFirst (contained chosen articles)), True, True)
                | chosen <- [minBound .. maxBound]
                , let pages = [map fst (listingArticles (cutList (View chosen number) articles)) | number <- [1 .. listingPages (cutList (View chosen 1) articles)]]
                ]
        , testProperty "the neighbor of an article takes its place, or is the new last one, when it leaves the list" . forAllShow collections summary $ \articles ->
            conjoin
                [ neighbor === expected
                | view <- [View chosen number | chosen <- [minBound .. maxBound], number <- [1 .. listingPages (cutList (View chosen 1) articles)]]
                , let listed = listingArticles (cutList view articles)
                , (position, (Revised article _, neighbor)) <- zip [0 ..] listed
                , position `elem` [0, 1, length listed - 2, length listed - 1]
                , let after = cutList view (filter ((/= articleId article) . articleId . revisedValue) articles)
                      remaining = identifiers (map fst (listingArticles after))
                      expected = listToMaybe (if listingView after == view then drop position remaining <> reverse remaining else reverse remaining)
                ]
        , testProperty "an article is found on its page, among all articles if the list doesn’t contain it" . forAllShow collections summary $ \articles ->
            conjoin
                [ (viewFilter <$> found, elem (articleId article) . identifiers . map fst . listingArticles . flip cutList articles <$> found)
                    === (Just (if chosen == OnlyUnread && articleState article == Read then Everything else chosen), Just True)
                | Revised article _ <- take 5 articles
                , chosen <- [minBound .. maxBound]
                , let found = pageWith chosen (articleId article) articles
                ]
        , testCase "an article that no list contains has no page" $
            pageWith Everything (articleId (numberedArticle 1)) [Revised (numberedArticle 2) (Revision 0)] @?= Nothing
        ]
  where
    queries =
        [ ("", View OnlyUnread 1)
        , ("?all", View Everything 1)
        , ("?all=", View Everything 1)
        , ("?all=false&all", View Everything 1)
        , ("?All&ALL=1", View OnlyUnread 1)
        , ("?page=2", View OnlyUnread 2)
        , ("?page=2&all", View Everything 2)
        , ("?page=2&page=3", View OnlyUnread 2)
        , ("?page=x&page=3", View OnlyUnread 1)
        , ("?page&page=3", View OnlyUnread 1)
        , ("?page=007", View OnlyUnread 7)
        , ("?p%61ge=%32", View OnlyUnread 2)
        , ("?added&utm_source=all&all&fbclid=page%3D3&page=4", View Everything 4)
        , ("?page=18446744073709551617", View OnlyUnread 1000000)
        ]
            <> [("?page=" <> malformed, View OnlyUnread 1) | malformed <- ["", "0", "-1", "%2B2", "+2", "2.0", "2x", "0x2", "1e3", "%D9%A2", "%FF", "2%00"]]

------------------------------------------------------------------------
-- Generators
------------------------------------------------------------------------

views :: Gen View
views = View <$> elements [minBound .. maxBound] <*> choose (1, 1000)

-- | Queries of names and values that a view uses, and of similar ones.
generatedQuery :: Gen Query
generatedQuery = listOf ((,) <$> elements ["all", "page", "added", "PAGE", ""] <*> value)
  where
    value = oneof [pure Nothing, Just <$> elements ["", "0", "-1", "x", "9999999999999999999999"], Just . encodeUtf8 . Text.show <$> choose (1, 5 :: Int)]

-- | Up to 170 articles in no particular order, which were added at three different times.
collections :: Gen [Revised Article]
collections = do
    count <- choose (0, 170)
    articles <- forM [1 .. count] $ \number -> do
        state <- elements [Unread, Read]
        created <- elements (map day [0, 1, 2])
        pure (Revised (setReadState state (numberedArticle number)){articleCreatedAt = created} (Revision 0))
    shuffle articles

------------------------------------------------------------------------
-- Collections
------------------------------------------------------------------------

-- | The articles that a list contains, in the order of the collection.
contained :: Filter -> [Revised Article] -> [Revised Article]
contained = \case
    OnlyUnread -> filter ((== Unread) . articleState . revisedValue)
    Everything -> id

-- | Newest first, and by identifier for the same time.
newestFirst :: [Revised Article] -> [Revised Article]
newestFirst = sortBy (comparing (Down . articleCreatedAt . revisedValue) <> comparing (articleId . revisedValue))

identifiers :: [Revised Article] -> [ArticleId]
identifiers = map (articleId . revisedValue)

summary :: [Revised Article] -> String
summary articles = show [(articleId article, articleState article, articleCreatedAt article) | Revised article _ <- articles]
