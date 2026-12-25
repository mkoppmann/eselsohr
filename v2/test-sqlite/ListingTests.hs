{- |
Module      : ListingTests
Description : Protected listing tests

'listingTests' compares the pages of generated collections with a filter and a sort of the same articles in Haskell.
The generated articles were added at three different times, so many of them share one, and their number is often close to a multiple of the page size.
Some of the lists are limited to a tag, to a searched text, or to both.
The same comparison covers the sizes of both lists, the number of all articles, the tags in use, the articles beside a page, and both kinds of focus.

Other cases cover the authority that a listing needs, malformed articles on and outside of the page, and the end of the transaction before the rows are checked.
-}
module ListingTests (listingTests) where

import BearerTests (goldenDigest, goldenToken, zeroDigest, zeroToken)
import Control.Monad (forM, forM_, (>=>))
import Data.Set qualified as Set
import Data.Text (Text)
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
import ListingModel (isFoundIn, listingOf, newestFirst)
import SqliteFixtures
import Test.Tasty (DependencyType (..), TestTree, localOption, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, QuickCheckTests (..), choose, elements, forAllShow, ioProperty, oneof, shuffle, testProperty, vectorOf)

listingTests :: TestTree
listingTests = testGroup "Protected listing" [pageTests, tagTests, searchTests, authorityTests, storageTests]

------------------------------------------------------------------------
-- Pages
------------------------------------------------------------------------

pageTests :: TestTree
pageTests =
    -- The properties share a processor and have a time limit, so they wait for each other.
    sequentialTestGroup
        "Pages"
        AllFinish
        [ localOption (QuickCheckTests 40) . testProperty "every page equals the one cut from a filtered and sorted list" . forAllShow limited summary $ \(limit, articles) ->
            ioProperty . withCollection articles $ \connection bearer ->
                forM_ [minBound .. maxBound] $ \chosen -> do
                    let pages = listingPages (expected articles (View chosen limit 1))
                    listings <- forM [1 .. pages] $ \page -> requireRight =<< list connection bearer (View chosen limit page) Nothing
                    assertSame (map (expected articles . View chosen limit) [1 .. pages]) listings
                    -- All pages together contain each article of the list once and in order.
                    let contained = [stored | stored <- newestFirst storedArticle articles, chosen == Everything || articleState (storedArticle stored) == Unread, matches limit (storedArticle stored)]
                    assertSame contained (concatMap listingArticles listings)
                    -- Outside of the list, the nearest page counts.
                    forM_ [(minBound, 1), (0, 1), (pages + 1, pages), (maxBound, pages)] $ \(page, nearest) ->
                        list connection bearer (View chosen limit page) Nothing >>= assertSame (Right (expected articles (View chosen limit nearest)))
        , focusTest "an identifier finds the page of every kind of article" (ShowArticle . articleId)
        , focusTest "a URL finds the page of every kind of article" (FindUrl . articleUrl)
        , testCase "a focus that the collection does not store changes nothing" $ do
            let stored = map (tagged "haskell" . numbered) [1 .. 60]
                missing = storedArticle (numbered 61)
            withCollection stored $ \connection bearer -> forM_ [ShowArticle (articleId missing), FindUrl (articleUrl missing)] $ \focus -> do
                let view = View OnlyUnread (only (tag "haskell")) 2
                list connection bearer view (Just focus) >>= assertSame (Right (expected stored view))
        , testCase "a listing shows a change that was made since the last one" . withCollection (map numbered [1 .. 51]) $ \connection bearer -> do
            list connection bearer (unlimited OnlyUnread 1) Nothing >>= (@?= Right 2) . fmap listingPages
            SQL.execute connection "DELETE FROM article WHERE id = ?" . Only =<< requireRight (toArticleBytes (articleId (storedArticle (numbered 51))))
            list connection bearer (unlimited OnlyUnread 2) Nothing >>= assertSame (Right (expected (map numbered [1 .. 50]) (unlimited OnlyUnread 1)))
        ]
  where
    matches (Limits named text) article = all (`elem` tagList (articleTags article)) named && all ((`isFoundIn` article) . renderSearchText) text
    focusTest name focusOn = localOption (QuickCheckTests 40) $ testGroup name [testProperty label (focusProperty focusOn chosen) | (label, chosen) <- [("from the unread articles", OnlyUnread), ("from all articles", Everything)]]
    focusProperty focusOn chosen = forAllShow limited summary $ \(limit, articles) ->
        ioProperty . withCollection articles $ \connection bearer ->
            forM_ (everyTenth articles) $ \(StoredArticle article _) -> do
                let view = View chosen limit 2
                    focus = Just (focusOn article)
                list connection bearer view focus >>= assertSame (Right (listingOf storedArticle articles view focus))

tagTests :: TestTree
tagTests =
    testGroup
        "Tags"
        [ testCase "an article without the tag of the view is found among all articles" . withCollection (tagged "rare" (numbered 1) : map numbered [2 .. 60]) $ \connection bearer -> do
            let find number = fmap listingView <$> list connection bearer (View OnlyUnread (only (tag "rare")) 1) (Just (ShowArticle (articleId (storedArticle (numbered number)))))
            find 1 >>= (@?= Right (View OnlyUnread (only (tag "rare")) 1))
            find 2 >>= (@?= Right (unlimited Everything 2))
        , testCase "a tag that no article has gives an empty list, beside the number of all articles and the tags in use" . withCollection [tagged "haskell" (numbered 1), numbered 2] $ \connection bearer -> do
            listing <- requireRight =<< list connection bearer (View Everything (only (tag "haskel")) 3) Nothing
            (listingView listing, null (listingArticles listing), listingTotal listing, listingTags listing) @?= (View Everything (only (tag "haskel")) 1, True, 2, Set.singleton (tag "haskell"))
        , testCase "a tag is compared as a whole, and its characters have no meaning" $ do
            let names = ["%", "_", "a", "ab", "a'b", "a%", "*", "[a]", "?", ":tag", "\"a\"", "\xe9", "e\x301"] <> [Text.replicate 49 "x" <> end | end <- ["y", "z"]]
            withCollection (zipWith tagged names (map numbered [1 ..])) $ \connection bearer -> forM_ (zip names [1 ..]) $ \(name, number) -> do
                listing <- requireRight =<< list connection bearer (View Everything (only (tag name)) 1) Nothing
                map (articleId . storedArticle) (listingArticles listing) @?= [articleId (storedArticle (numbered number))]
        , testCase "only the 200 most used tags are listed" $ do
            -- The last article repeats the tags of another one, which come last in the order of their characters.
            let own number = [Text.show (100 * number + index) | index <- [0 .. 9 :: Int]]
                articles = [tagged (Text.intercalate "," (own number)) (numbered number) | number <- [1 .. 21]] <> [tagged (Text.intercalate "," (own 9)) (numbered 22)]
            withCollection articles $ \connection bearer -> do
                listing <- requireRight =<< list connection bearer (unlimited OnlyUnread 1) Nothing
                assertSame (expected articles (unlimited OnlyUnread 1)) listing
                Set.size (listingTags listing) @?= 200
                assertBool "a tag of two articles is missing" (Set.fromList (map tag (own 9)) `Set.isSubsetOf` listingTags listing)
        , testCase "a malformed tag fails only the pages with its article" . forM_ ["'Haskell'", "CAST(x'ff' AS TEXT)"] $ \malformed -> withCollection (tagged "haskell" (numbered 1) : map numbered [2 .. 120]) $ \connection bearer -> do
            SQL.execute_ connection ("UPDATE article_tag SET tag = " <> malformed)
            results <- forM [1 .. 3] $ \page -> fmap listingTags <$> list connection bearer (unlimited Everything page) Nothing
            results @?= [Right Set.empty, Right Set.empty, Left StoreCorrupt]
        , testCase "a tag that is NULL is missing from the tags in use" . withCollection [tagged "haskell" (numbered 1), numbered 2] $ \connection bearer -> do
            -- The table forbids it, but a damaged file can contain it.
            SQL.execute_ connection "PRAGMA foreign_keys = OFF"
            SQL.execute_ connection "CREATE TABLE copy AS SELECT article_id, tag FROM article_tag UNION ALL SELECT id, NULL FROM article"
            SQL.execute_ connection "DROP TABLE article_tag"
            SQL.execute_ connection "ALTER TABLE copy RENAME TO article_tag"
            SQL.execute_ connection "PRAGMA foreign_keys = ON"
            listing <- list connection bearer (unlimited Everything 1) Nothing
            fmap listingTags listing @?= Right (Set.singleton (tag "haskell"))
        ]

searchTests :: TestTree
searchTests =
    testGroup
        "Search"
        [ testCase "a text is found in titles and URLs without regard to case" . withCollection (addressed "https://example.com/News/Haskell" (numbered 9) : zipWith titled titles (map numbered [1 ..])) $ \connection bearer ->
            forM_ searches $ \(text, numbers) -> do
                listing <- requireRight =<< list connection bearer (View Everything (search text) 1) Nothing
                (text, map (revisedNumber . storedRevision) (listingArticles listing)) @?= (text, numbers)
        , testCase "the characters of a text have no meaning" $ do
            let texts = ["%", "_", "*", "?", "[a]", "'", "\"", ":text", "\\", "a%b", "--", "\xe9", "e\x301"]
            withCollection (titled "nothing" (numbered 0) : zipWith titled texts (map numbered [1 ..])) $ \connection bearer -> forM_ (zip texts [1 ..]) $ \(text, number) -> do
                listing <- requireRight =<< list connection bearer (View Everything (search text) 1) Nothing
                (text, map (revisedNumber . storedRevision) (listingArticles listing)) @?= (text, [other | (contains, other) <- reverse (zip texts [1 ..]), text `Text.isInfixOf` contains])
                assertBool "the article with this title is missing" (number `elem` map (revisedNumber . storedRevision) (listingArticles listing))
        , testCase "only the first 500 characters of a URL are searched" $ do
            let long number before = addressed (Text.justifyLeft before 'x' "https://example.com/" <> "needle") (numbered number)
            withCollection [long 1 494, long 2 495] $ \connection bearer -> do
                listing <- requireRight =<< list connection bearer (View Everything (search "needle") 1) Nothing
                map storedRevision (listingArticles listing) @?= [1]
        , testCase "a text that no article contains gives an empty list, beside the number of all articles and the tags in use" . withCollection [tagged "haskell" (numbered 1), numbered 2] $ \connection bearer -> do
            listing <- requireRight =<< list connection bearer (View Everything (search "haskell") 3) Nothing
            (listingView listing, null (listingArticles listing), listingTotal listing, listingTags listing) @?= (View Everything (search "haskell") 1, True, 2, Set.singleton (tag "haskell"))
        , testCase "an article without the text or the tag of the view is found among all articles" . withCollection (tagged "rare" (titled "Needle" (numbered 1)) : tagged "rare" (numbered 2) : titled "Needle" (numbered 3) : map numbered [4 .. 60]) $ \connection bearer -> do
            let limits = Limits (Just (tag "rare")) (Just (searched "needle"))
                find number = fmap listingView <$> list connection bearer (View OnlyUnread limits 1) (Just (ShowArticle (articleId (storedArticle (numbered number)))))
            find 1 >>= (@?= Right (View OnlyUnread limits 1))
            forM_ [2, 3] $ find >=> (@?= Right (unlimited Everything 2))
        ]
  where
    revisedNumber = fromInteger :: Integer -> Int
    titles = ["Über Straßen", "ÜBER ALLES", "uber", "u\x308\&ber", "ΟΔΟΣ", "ﬁne", "Haskell", "Plain"]
    -- The URLs are https://example.com/1 and so on, and the newest article comes first.
    searches =
        [ ("über", [2, 1])
        , ("ÜBER", [2, 1])
        , ("strasse", [1])
        , ("STRAẞE", [1])
        , ("r  s", [1])
        , ("οδος", [5])
        , ("fine", [6])
        , (" haskell ", [9, 7])
        , ("Example.com/news", [9])
        , ("EXAMPLE.com/3", [3])
        , ("com/8 ", [8])
        , ("haskell plain", [])
        ]

------------------------------------------------------------------------
-- Authority
------------------------------------------------------------------------

authorityTests :: TestTree
authorityTests =
    testGroup
        "Authority"
        [ testCase "only ReadArticles on the whole collection permits a listing, and a denial reads neither articles nor tags" $
            forM_ [([ReadArticles], WholeCollection collection, True), (filter (/= ReadArticles) [minBound .. maxBound], WholeCollection collection, False), ([minBound .. maxBound], OneArticle collection articleIdentifier, False)] $ \(permissions, scope, allowed) ->
                forM_ ["article", "article_tag"] $ \table -> withCollection [articleFixture] $ \connection _ -> do
                    insertGrant connection collection (childOf permissions scope)
                    bearer <- requireRight (parseBearer zeroToken)
                    -- Without the table, a query on it would be a fault.
                    SQL.execute_ connection "PRAGMA foreign_keys = OFF"
                    SQL.execute_ connection ("ALTER TABLE " <> table <> " RENAME TO hidden")
                    SQL.execute_ connection "PRAGMA foreign_keys = ON"
                    forM_ ((,) <$> [noLimits, only (tag "haskell"), search "article"] <*> [Nothing, Just (ShowArticle articleIdentifier), Just (FindUrl (articleUrl (storedArticle articleFixture)))]) $ \(limit, focus) ->
                        list connection bearer (View Everything limit 1) focus >>= assertLeft (if allowed then StoreFault else StoreDenied)
        , testCase "an unknown bearer and an expired grant are denied" . withCollection [articleFixture] $ \connection _ -> do
            bearer <- requireRight (parseBearer zeroToken)
            list connection bearer (unlimited Everything 1) Nothing >>= assertLeft StoreDenied
            insertGrant connection collection (childOf [ReadArticles] (WholeCollection collection))
            listAt deadline connection bearer (unlimited Everything 1) Nothing >>= assertLeft StoreDenied
            list connection bearer (unlimited Everything 1) Nothing >>= assertSame (Right (expected [articleFixture] (unlimited Everything 1)))
        , testCase "a checked request keeps its view and focus after another check" . withCollection (map numbered [1 .. 120]) $ \connection bearer -> do
            let named = articleUrl (storedArticle (numbered 7))
            (first, second) <-
                requireRight
                    =<< runReadTransaction
                        connection
                        bearer
                        (pure instant)
                        ( do
                            one <- checkList (unlimited Everything 3) (Just (FindUrl named))
                            other <- checkList (View OnlyUnread (only (tag "haskell")) 1) Nothing
                            (,) <$> selectListing one <*> selectListing other
                        )
            (listingView first, fmap (rowArticleId . snd) (listingFound first)) @?= (unlimited Everything 3, Just (fixture (toArticleBytes (articleId (storedArticle (numbered 7))))))
            (listingView second, null (listingFound second)) @?= (View OnlyUnread (only (tag "haskell")) 1, True)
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
            results <- forM [1 .. 4] $ \page -> either Just (const Nothing) <$> list connection bearer (unlimited Everything page) Nothing
            results @?= [Nothing, Just StoreCorrupt, Just StoreCorrupt, Nothing]

            -- Number 1 is on the last page, but its URL is requested with the first one.
            SQL.execute_ connection "UPDATE article SET title = ' ' WHERE created_at = 1"
            list connection bearer (unlimited Everything 1) (Just (FindUrl (articleUrl (storedArticle (numbered 1))))) >>= assertLeft StoreCorrupt
        , testCase "duplicate articles are corruption" . withCollection (map numbered [1 .. 100]) $ \connection bearer -> do
            replaceArticles connection "SELECT * FROM article UNION ALL SELECT * FROM article WHERE created_at = 1"
            -- One copy is the last article of the second page, and the other one comes after it.
            list connection bearer (unlimited Everything 2) Nothing >>= assertLeft StoreCorrupt
        , testCase "a focus on a duplicate article is corruption" . withCollection (map numbered [1 .. 100]) $ \connection bearer -> do
            replaceArticles connection "SELECT * FROM article UNION ALL SELECT * FROM article WHERE created_at = 60"
            let copied = storedArticle (numbered 60)
            forM_ [ShowArticle (articleId copied), FindUrl (articleUrl copied)] $ \focus ->
                list connection bearer (unlimited Everything 1) (Just focus) >>= assertLeft StoreCorrupt
        , testCase "a page with more or fewer rows than the sizes promise is corruption" . withCollection (map numbered [1 .. 120]) $ \connection bearer ->
            -- A column with this name replaces the number of the row.
            forM_ ["SELECT *, 1 AS rowid FROM article", "SELECT id, title, title_folded, url, state, created_at, revision, NULL AS rowid FROM article"] $ \articles -> do
                replaceArticles connection articles
                forM_ [1 .. 3] $ \page -> list connection bearer (unlimited Everything page) Nothing >>= assertLeft StoreCorrupt
        , testCase "a damaged article doesn’t change the page of a named one" . withCollection (map numbered [1 .. 120]) $ \connection bearer -> do
            replaceArticles connection "SELECT id, title, title_folded, url, iif(created_at = 120, NULL, state) AS state, created_at, revision FROM article"
            forM_ [(70, 2), (20, 3)] $ \(number, page) -> do
                listing <- list connection bearer (unlimited Everything 1) (Just (ShowArticle (articleId (storedArticle (numbered number)))))
                fmap listingView listing @?= Right (unlimited Everything page)
        , testCase "an article without a folded title is found among all articles" . withCollection (map numbered [1 .. 120]) $ \connection bearer -> do
            replaceArticles connection "SELECT id, title, iif(created_at = 60, NULL, title_folded) AS title_folded, url, state, created_at, revision FROM article"
            listing <- list connection bearer (View Everything (search "article") 1) (Just (ShowArticle (articleId (storedArticle (numbered 60)))))
            fmap listingView listing @?= Right (unlimited Everything 2)
        , testCase "an article with a URL but without a place is corruption" . withCollection (map numbered [1 .. 3]) $ \connection bearer -> do
            -- The index of the identifiers becomes the empty one of another table.
            SQL.execute_ connection "CREATE TABLE forged (id BLOB PRIMARY KEY)"
            SQL.execute_ connection "PRAGMA writable_schema = ON"
            SQL.execute_ connection "UPDATE sqlite_schema SET rootpage = (SELECT rootpage FROM sqlite_schema WHERE name = 'sqlite_autoindex_forged_1') WHERE name = 'sqlite_autoindex_article_1'"
            SQL.execute_ connection "PRAGMA writable_schema = RESET"
            list connection bearer (unlimited Everything 1) (Just (FindUrl (articleUrl (storedArticle (numbered 1))))) >>= assertLeft StoreCorrupt
        , testCase "rows are checked after the transaction has been committed" . withCollection [articleFixture] $ \connection bearer -> do
            SQL.execute_ connection "UPDATE article SET url = 'invalid'"
            -- Only a commit keeps this write, because a failure inside the transaction rolls it back.
            let clock = SQL.execute_ connection "UPDATE article SET revision = 42" >> pure instant
            listArticles connection bearer clock (unlimited Everything 1) Nothing >>= assertLeft StoreCorrupt
            SQL.query_ connection "SELECT revision FROM article" >>= (@?= [Only (42 :: Int)])
            Direct.getAutoCommit (connectionHandle connection) >>= (@?= True)
        ]

------------------------------------------------------------------------
-- The expected listings
------------------------------------------------------------------------

-- | The listing of an existing page without a focus, computed from all articles.
expected :: [StoredArticle] -> View -> Listing StoredArticle
expected articles view = listingOf storedArticle articles view Nothing

------------------------------------------------------------------------
-- Generated collections
------------------------------------------------------------------------

collections :: Gen [StoredArticle]
collections = do
    count <- oneof [choose (0, 10), choose (49, 52), choose (99, 102), choose (100, 160)]
    states <- elements [[Unread], [Unread, Read], [Read]]
    identifiers <- shuffle [1 .. count]
    changes <- vectorOf count ((,,,,) <$> elements states <*> choose (0, 2) <*> elements ["", "haskell", "haskell, security", "functional programming, haskell"] <*> elements ["Article", "Über Straßen", "ΟΔΟΣ", "100% [a]*"] <*> elements ["", "Path/"])
    pure [stored{storedArticle = (setReadState state (retag (fixture (parseTags tags)) (storedArticle stored))){articleCreatedAt = fromTimestamp time}} | (number, (state, time, tags, title, path)) <- zip identifiers changes, let stored = titled title (addressed ("https://example.com/" <> path <> Text.show number) (numbered number))]

-- | A collection with the limits of its lists, which are often none.
limited :: Gen (Limits, [StoredArticle])
limited = (,) <$> oneof [pure noLimits, Limits <$> elements [Nothing, Just (tag "haskell"), Just (tag "security")] <*> oneof [pure Nothing, Just . searched <$> elements texts]] <*> collections
  where
    texts = ["über", "STRASSE", "οδος", "% [A]*", "article", "COM/1", "pATH/1", "7", "missing"]

everyTenth :: [a] -> [a]
everyTenth items = [item | (index, item) <- zip [0 :: Int ..] items, index `mod` 10 == 0]

summary :: (Limits, [StoredArticle]) -> String
summary (limit, articles) = show (limit, [(articleId article, articleTitle article, articleState article, articleCreatedAt article, articleTags article) | StoredArticle article _ <- articles])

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

tag :: Text -> Tag
tag = fixture . mkTag

-- | A tag as the only limit.
only :: Tag -> Limits
only name = Limits (Just name) Nothing

-- | A text as the only limit.
search :: Text -> Limits
search text = Limits Nothing (Just (searched text))

searched :: Text -> SearchText
searched = fixture . mkSearchText

titled :: Text -> StoredArticle -> StoredArticle
titled title stored = stored{storedArticle = rename (fixture (mkTitle title)) (storedArticle stored)}

addressed :: Text -> StoredArticle -> StoredArticle
addressed url stored = stored{storedArticle = (storedArticle stored){articleUrl = fixture (parseWebUrl url)}}

tagged :: Text -> StoredArticle -> StoredArticle
tagged tags stored = stored{storedArticle = retag (fixture (parseTags tags)) (storedArticle stored)}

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
