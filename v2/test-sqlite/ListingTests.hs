{- |
Module      : ListingTests
Description : Protected listing tests

'listingTests' compares the pages of generated collections with a filter and a sort of the same articles in Haskell.
The generated articles were added at three different times, so many of them share one, and their number is often close to a multiple of the page size.
The same comparison covers the sizes of both lists, the articles beside a page, and both kinds of focus.

Other cases cover the authority that a listing needs, malformed articles on and outside of the page, and the end of the transaction before the rows are checked.
-}
module ListingTests (listingTests) where

import BearerTests (goldenDigest, goldenToken, zeroDigest, zeroToken)
import Control.Monad (forM, forM_, (>=>))
import Data.List (elemIndex, sortOn)
import Data.Maybe (listToMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection (..), Only (..))
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3.Direct qualified as Direct
import Eselsohr.Article
import Eselsohr.Capability
import Eselsohr.Id
import Eselsohr.Listing
import Eselsohr.Store.SQLite.Articles
import Eselsohr.Store.SQLite.Bearer (Bearer, parseBearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Schema (initializeSchema)
import Eselsohr.WebUrl (WebUrl, parseWebUrl)
import SqliteFixtures
import Test.Tasty (TestTree, localOption, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, QuickCheckTests (..), choose, elements, forAllShow, ioProperty, oneof, shuffle, testProperty, vectorOf)

listingTests :: TestTree
listingTests = testGroup "Protected listing" [pageTests, authorityTests, storageTests]

------------------------------------------------------------------------
-- Pages
------------------------------------------------------------------------

pageTests :: TestTree
pageTests =
    testGroup
        "Pages"
        [ localOption (QuickCheckTests 40) . testProperty "every page equals the one cut from a filtered and sorted list" . forAllShow collections summary $ \articles ->
            ioProperty . withCollection articles $ \connection bearer ->
                forM_ [minBound .. maxBound] $ \chosen -> do
                    let pages = listingPages (expected articles (View chosen 1))
                    forM_ [1 .. pages] $ \page ->
                        list connection bearer (View chosen page) Nothing >>= assertSame (Right (expected articles (View chosen page)))
                    -- Outside of the list, the nearest page counts.
                    forM_ [(minBound, 1), (0, 1), (pages + 1, pages), (maxBound, pages)] $ \(page, nearest) ->
                        list connection bearer (View chosen page) Nothing >>= assertSame (Right (expected articles (View chosen nearest)))
        , localOption (QuickCheckTests 40) . testProperty "a focus finds the page of every kind of article" . forAllShow collections summary $ \articles ->
            ioProperty . withCollection articles $ \connection bearer ->
                forM_ (everyTenth articles) $ \stored -> forM_ [minBound .. maxBound] $ \chosen -> do
                    let article = storedArticle stored
                        place = placeOf articles article
                        shown = if chosen == OnlyUnread && articleState article == Read then Everything else chosen

                    list connection bearer (View chosen 2) (Just (ShowArticle (articleId article))) >>= assertSame (Right (expected articles (View shown (place shown))))
                    list connection bearer (View chosen 2) (Just (FindUrl (articleUrl article)))
                        >>= assertSame (Right (expected articles (View chosen 2)){listingFound = Just (View Everything (place Everything), stored)})
        , testCase "a focus that the collection does not store changes nothing" $ do
            let stored = numbered 1
                missing = storedArticle (numbered 2)
            withCollection [stored] $ \connection bearer -> forM_ [ShowArticle (articleId missing), FindUrl (articleUrl missing)] $ \focus ->
                list connection bearer (View Everything 1) (Just focus) >>= assertSame (Right (expected [stored] (View Everything 1)))
        , testCase "a listing shows a change that was made since the last one" . withCollection (map numbered [1 .. 51]) $ \connection bearer -> do
            list connection bearer (View OnlyUnread 1) Nothing >>= (@?= Right 2) . fmap listingPages
            SQL.execute connection "DELETE FROM article WHERE id = ?" . Only =<< requireRight (toArticleBytes (articleId (storedArticle (numbered 51))))
            list connection bearer (View OnlyUnread 2) Nothing >>= assertSame (Right (expected (map numbered [1 .. 50]) (View OnlyUnread 1)))
        ]

------------------------------------------------------------------------
-- Authority
------------------------------------------------------------------------

authorityTests :: TestTree
authorityTests =
    testGroup
        "Authority"
        [ testCase "only ReadArticles on the whole collection permits a listing, and a denial reads no article" $
            forM_ [([ReadArticles], WholeCollection collection, True), (filter (/= ReadArticles) [minBound .. maxBound], WholeCollection collection, False), ([minBound .. maxBound], OneArticle collection articleIdentifier, False)] $ \(permissions, scope, allowed) ->
                withCollection [articleFixture] $ \connection _ -> do
                    insertGrant connection collection (childOf permissions scope)
                    bearer <- requireRight (parseBearer zeroToken)
                    -- Without the table, a query on it would be a fault.
                    SQL.execute_ connection "PRAGMA foreign_keys = OFF"
                    SQL.execute_ connection "ALTER TABLE article RENAME TO hidden"
                    SQL.execute_ connection "PRAGMA foreign_keys = ON"
                    forM_ [Nothing, Just (ShowArticle articleIdentifier), Just (FindUrl (articleUrl (storedArticle articleFixture)))] $
                        list connection bearer (View Everything 1) >=> assertLeft (if allowed then StoreFault else StoreDenied)
        , testCase "an unknown bearer and an expired grant are denied" . withCollection [articleFixture] $ \connection _ -> do
            bearer <- requireRight (parseBearer zeroToken)
            list connection bearer (View Everything 1) Nothing >>= assertLeft StoreDenied
            insertGrant connection collection (childOf [ReadArticles] (WholeCollection collection))
            listAt deadline connection bearer (View Everything 1) Nothing >>= assertLeft StoreDenied
            list connection bearer (View Everything 1) Nothing >>= assertSame (Right (expected [articleFixture] (View Everything 1)))
        , testCase "a checked request keeps its view and focus after another check" . withCollection (map numbered [1 .. 120]) $ \connection bearer -> do
            let named = articleUrl (storedArticle (numbered 7))
            (first, second) <-
                requireRight
                    =<< runReadTransaction
                        connection
                        bearer
                        (pure instant)
                        ( do
                            one <- checkList (View Everything 3) (Just (FindUrl named))
                            other <- checkList (View OnlyUnread 1) Nothing
                            (,) <$> selectListing one <*> selectListing other
                        )
            (listingView first, fmap (rowArticleId . snd) (listingFound first)) @?= (View Everything 3, Just (fixture (toArticleBytes (articleId (storedArticle (numbered 7))))))
            (listingView second, null (listingFound second)) @?= (View OnlyUnread 1, True)
        ]

------------------------------------------------------------------------
-- Stored state
------------------------------------------------------------------------

storageTests :: TestTree
storageTests =
    testGroup
        "Stored state"
        [ testCase "a malformed article fails only the pages that contain it or lie beside it" . withCollection (map numbered [1 .. 200]) $ \connection bearer -> do
            -- The newest article has the number 200, so number 100 is the first one of the third page.
            SQL.execute connection "UPDATE article SET url = 'invalid' WHERE id = ?" . Only =<< requireRight (toArticleBytes (articleId (storedArticle (numbered 100))))
            results <- forM [1 .. 4] $ \page -> either Just (const Nothing) <$> list connection bearer (View Everything page) Nothing
            results @?= [Nothing, Just StoreCorrupt, Just StoreCorrupt, Nothing]

            -- Number 1 is on the last page, but its URL is requested with the first one.
            SQL.execute_ connection "UPDATE article SET title = ' ' WHERE created_at = 1"
            list connection bearer (View Everything 1) (Just (FindUrl (articleUrl (storedArticle (numbered 1))))) >>= assertLeft StoreCorrupt
        , testCase "duplicate articles are corruption" . withCollection (map numbered [1 .. 100]) $ \connection bearer -> do
            replaceArticles connection "SELECT * FROM article UNION ALL SELECT * FROM article WHERE created_at = 1"
            -- One copy is the last article of the second page, and the other one comes after it.
            list connection bearer (View Everything 2) Nothing >>= assertLeft StoreCorrupt
        , testCase "a focus on a duplicate article is corruption" . withCollection (map numbered [1 .. 100]) $ \connection bearer -> do
            replaceArticles connection "SELECT * FROM article UNION ALL SELECT * FROM article WHERE created_at = 60"
            let copied = storedArticle (numbered 60)
            forM_ [ShowArticle (articleId copied), FindUrl (articleUrl copied)] $ \focus ->
                list connection bearer (View Everything 1) (Just focus) >>= assertLeft StoreCorrupt
        , testCase "a page with more or fewer rows than the sizes promise is corruption" . withCollection (map numbered [1 .. 120]) $ \connection bearer ->
            -- A column with this name replaces the number of the row.
            forM_ ["SELECT *, 1 AS rowid FROM article", "SELECT id, title, url, state, created_at, revision, NULL AS rowid FROM article"] $ \articles -> do
                replaceArticles connection articles
                forM_ [1 .. 3] $ \page -> list connection bearer (View Everything page) Nothing >>= assertLeft StoreCorrupt
        , testCase "an article with a URL but without a place is corruption" . withCollection (map numbered [1 .. 3]) $ \connection bearer -> do
            -- The index of the identifiers becomes the empty one of another table.
            SQL.execute_ connection "CREATE TABLE forged (id BLOB PRIMARY KEY)"
            SQL.execute_ connection "PRAGMA writable_schema = ON"
            SQL.execute_ connection "UPDATE sqlite_schema SET rootpage = (SELECT rootpage FROM sqlite_schema WHERE name = 'sqlite_autoindex_forged_1') WHERE name = 'sqlite_autoindex_article_1'"
            SQL.execute_ connection "PRAGMA writable_schema = RESET"
            list connection bearer (View Everything 1) (Just (FindUrl (articleUrl (storedArticle (numbered 1))))) >>= assertLeft StoreCorrupt
        , testCase "rows are checked after the transaction has been committed" . withCollection [articleFixture] $ \connection bearer -> do
            SQL.execute_ connection "UPDATE article SET url = 'invalid'"
            -- Only a commit keeps this write, because a failure inside the transaction rolls it back.
            let clock = SQL.execute_ connection "UPDATE article SET revision = 42" >> pure instant
            listArticles connection bearer clock (View Everything 1) Nothing >>= assertLeft StoreCorrupt
            SQL.query_ connection "SELECT revision FROM article" >>= (@?= [Only (42 :: Int)])
            Direct.getAutoCommit (connectionHandle connection) >>= (@?= True)
        ]

------------------------------------------------------------------------
-- The expected listings
------------------------------------------------------------------------

-- | The listing of an existing page without a focus, computed from all articles.
expected :: [StoredArticle] -> View -> Listing StoredArticle
expected articles (View chosen requested) =
    Listing
        { listingView = View chosen page
        , listingSizes = Sizes (length (contained OnlyUnread articles)) (length articles)
        , listingBefore = if page == 1 then Nothing else Just (last before)
        , listingArticles = shown
        , listingAfter = listToMaybe after
        , listingFound = Nothing
        }
  where
    ordered = contained chosen articles
    page = min requested (max 1 ((length ordered + 49) `div` 50))
    (before, rest) = splitAt (50 * (page - 1)) ordered
    (shown, after) = splitAt 50 rest

-- | The page of an article in a list that contains it.
placeOf :: [StoredArticle] -> Article -> Filter -> Int
placeOf articles article chosen = maybe (error "not in this list") ((+ 1) . (`div` 50)) (elemIndex (articleId article) (map (articleId . storedArticle) (contained chosen articles)))

-- | The articles of a list, newest first, and by identifier for the same time.
contained :: Filter -> [StoredArticle] -> [StoredArticle]
contained chosen = sortOn (order . storedArticle) . filter ((`elem` states) . articleState . storedArticle)
  where
    order article = (Down (articleCreatedAt article), articleId article)
    states = case chosen of
        OnlyUnread -> [Unread]
        Everything -> [Unread, Read]

------------------------------------------------------------------------
-- Generated collections
------------------------------------------------------------------------

collections :: Gen [StoredArticle]
collections = do
    count <- oneof [choose (0, 10), choose (49, 52), choose (99, 102), choose (100, 160)]
    states <- elements [[Unread], [Unread, Read], [Read]]
    identifiers <- shuffle [1 .. count]
    changes <- vectorOf count ((,) <$> elements states <*> choose (0, 2))
    pure [stored{storedArticle = (setReadState state (storedArticle stored)){articleCreatedAt = fromTimestamp time}} | (number, (state, time)) <- zip identifiers changes, let stored = numbered number]

everyTenth :: [a] -> [a]
everyTenth items = [item | (index, item) <- zip [0 :: Int ..] items, index `mod` 10 == 0]

summary :: [StoredArticle] -> String
summary articles = show [(articleId article, articleState article, articleCreatedAt article) | StoredArticle article _ <- articles]

------------------------------------------------------------------------
-- Fixtures
------------------------------------------------------------------------

instant, deadline :: UTCTime
instant = fromTimestamp 1000000
deadline = fromTimestamp 2000000

-- | An unread article whose identifier, URL, and revision contain its number, and which is newer than those with smaller numbers.
numbered :: Int -> StoredArticle
numbered number = StoredArticle (newArticle identifier title url (fromTimestamp (fromIntegral number))) (toInteger number)
  where
    identifier = fixture (parseArticleId ("123e4567-e89b-42d3-a456-" <> Text.justifyRight 12 '0' (Text.show number)))
    title = fixture (mkTitle ("Article " <> Text.show number))
    url = fixture (parseWebUrl ("https://example.com/" <> Text.show number)) :: WebUrl

fixture :: (Show e) => Either e a -> a
fixture = either (error . show) id

childOf :: [Permission] -> Scope -> StoredGrant
childOf permissions scope = childFixture{storedGrant = (storedGrant childFixture){grantPermissions = Set.fromList permissions, grantScope = scope, grantExpiresAt = Just deadline}, storedTokenHash = zeroDigest}

-- | A collection with its owner grant and the articles, and the bearer of the owner.
withCollection :: [StoredArticle] -> (Connection -> Bearer -> IO a) -> IO a
withCollection articles use = withEmptyDatabase $ \_ _ connection -> do
    -- The properties create many collections, which don’t have to survive a power loss.
    SQL.execute_ connection "PRAGMA synchronous = OFF"
    requireRight =<< initializeSchema connection collection
    insertGrant connection collection rootFixture{storedTokenHash = goldenDigest}
    SQL.withTransaction connection $ mapM_ (insertArticle connection) articles
    bearer <- requireRight (parseBearer goldenToken)
    use connection bearer

-- | Replace the articles by the result of a query, without the constraints and indexes of the table.
replaceArticles :: Connection -> SQL.Query -> IO ()
replaceArticles connection articles = do
    SQL.execute_ connection "PRAGMA foreign_keys = OFF"
    SQL.execute_ connection ("CREATE TABLE copy AS " <> articles)
    SQL.execute_ connection "DROP TABLE article"
    SQL.execute_ connection "ALTER TABLE copy RENAME TO article"
    SQL.execute_ connection "PRAGMA foreign_keys = ON"

list :: Connection -> Bearer -> View -> Maybe Focus -> IO (Either StoreError (Listing StoredArticle))
list = listAt instant

listAt :: UTCTime -> Connection -> Bearer -> View -> Maybe Focus -> IO (Either StoreError (Listing StoredArticle))
listAt now connection bearer = listArticles connection bearer (pure now)
