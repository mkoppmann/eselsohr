{- |
Module      : FeedTests
Description : Tests of the feed of a link that only allows reading

They read a feed as a tree of elements, through the whole application and real collections.
-}
module FeedTests (feedTests) where

import Control.Monad (forM, forM_, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (ord)
import Data.List (nub)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Time (addUTCTime)
import Eselsohr.Article (Article (..), ArticleState (..), mkTag, mkTitle, renderTag, renderTitle, setReadState)
import Eselsohr.Capability (Permission (..))
import Eselsohr.Id (renderCollectionId)
import Faults
import Holders
import Markup
import Network.Wai (requestHeaders)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, arbitrary, conjoin, forAll, ioProperty, listOf1, oneof, suchThatMap, testProperty, (===))
import Test.Tasty.QuickCheck qualified as QuickCheck
import WebFixtures
import Prelude hiding (until)

feedTests :: TestTree
feedTests = testGroup "Feed" [holderTests, contentTests, endTests, repetitionTests]

holderTests :: TestTree
holderTests =
    testGroup
        "Links"
        [ testCase "a link that reads the collection and does nothing else has a feed" . withOwner $ \owner -> do
            store owner [numberedArticle 1]
            reader <- addLink owner (permitting [ReadArticles])
            opened <- addLink owner (unopened (permitting [ReadArticles])) >>= openLink
            -- Without Delegate, a link has no others that it could manage.
            managing <- addLink owner (permitting [ReadArticles, InspectLinks, RevokeLinks])
            forM_ [reader, opened, managing] $ \holder -> do
                feed <- openAt holder "/feed"
                (exchangeStatus feed, lookup "Content-Type" (exchangeHeaders feed)) @?= (200, Just "application/atom+xml; charset=utf-8")
                entriesOf feed @?= ["Article 1"]
        , testCase "every other holder gets its own page instead" . withOwner $ \owner -> do
            store owner [numberedArticle 1]
            others <- mapM (addLink owner) $ [permitting [ReadArticles, permission] | permission <- allBut [ReadArticles, InspectLinks, RevokeLinks]] <> [permitting [AddArticles], permitting [], (permitting [ReadArticles]){onlyFor = Just (numberedArticle 1)}, (permitting [ReadArticles, AddArticles]){additionsLeft = Just 0}]
            forM_ (owner : others) $ \holder -> do
                page <- open holder
                page `lacks` ["Feed of", "/feed", "<link"]
                openAt holder "/feed" >>= assertSameResponse page
                openAt holder "/feed?all" >>= \response -> openAt holder "?all" >>= (`assertSameResponse` response)
        , testCase "the page of the link leads to the feed in its head and its text, with the tag and the searched text of its list" . withReader $ \owner reader -> do
            store owner [(if even number then tagged "c++ & c" else id) (numberedArticle number) | number <- [1 .. 120]]
            forM_ [("", ""), ("?all&page=2", ""), ("?tag=c%2B%2B%20%26%20c&page=2", "?tag=c%2B%2B%20%26%20c"), ("?all&search=article+1&tag=c%2B%2B%20%26%20c", "?tag=c%2B%2B%20%26%20c&search=article%201")] $ \(query, limits) -> do
                page <- pageOf <$> openAt reader query
                let feed = "/b/" <> bearerOf reader <> "/feed" <> limits
                [link | Element "link" link _ <- elements ["link"] page] @?= [[("rel", "alternate"), ("type", "application/atom+xml"), ("href", feed)]]
                [text' | link <- elements ["a"] page, attribute "href" link == Just feed, let { text' = content link }] @?= ["Feed of new articles" <> (if limits == "" then "" else " that match your search")]
                filter ("feed reader" `Text.isInfixOf`) (contents ["p"] page) @?= ["Copy the address of this feed into a feed reader to learn about new articles. Whoever runs the feed reader can then read this collection too."]
        , testCase "whoever can create a link for a feed finds the form below the list, and nobody else" . withOwner $ \owner -> do
            store owner (map (tagged "cities" . numberedArticle) [1 .. 120])
            let offers holder = elem "Create a feed link" . contents ["a"] . pageOf <$> open holder
                every = [minBound .. maxBound]
            able <- mapM (addLink owner) [permitting [ReadArticles, Delegate], permitting every]
            unable <- mapM (addLink owner) [permitting (allBut [Delegate]), permitting (allBut [ReadArticles]), (permitting every){onlyFor = Just (numberedArticle 1)}]
            mapM offers (owner : able) >>= (@?= [True, True, True])
            mapM offers unable >>= (@?= [False, False, False])
            forM_ ["", "?all&page=2", "?tag=cities&search=article"] $ \query -> do
                page <- pageOf <$> openAt owner query
                [attribute "href" link | link <- elements ["a"] page, content link == "Create a feed link"] @?= [Just ("/b/" <> bearerOf owner <> "/link" <> query <> "#feed")]
                filter ("feed reader" `Text.isInfixOf`) (contents ["p"] page) @?= ["It lets others see new articles in their feed readers, and allows nothing but reading."]
        , testCase "an expired, revoked, or unknown link is denied" . withOwner $ \owner -> do
            expired <- addLink owner (permitting [ReadArticles]){until = day 1}
            revoked <- addLink owner (permitting [ReadArticles])
            removeLink revoked
            forM_ [expired, revoked, stranger owner] $ (`openAt` "/feed") >=> assertDenied
        ]

contentTests :: TestTree
contentTests =
    testGroup
        "Content"
        [ testCase "an entry has the title, the address, the tags, and the time of its article" . withReader $ \owner reader -> do
            store owner [tagged "long reads, Haskell" (numberedArticle 1){articleCreatedAt = addUTCTime 49507.6 (day 1)}]
            feed <- openAt reader "/feed"
            [identifier] <- pure (entryIdentifiers feed)
            [node | Element "entry" _ children <- elements ["entry"] (treeOf feed), node <- children]
                @?= [ Element "id" [] [Content identifier]
                    , Element "title" [] [Content "Article 1"]
                    , Element "link" [("href", "https://example.com/1")] []
                    , Element "updated" [] [Content "2026-01-02T13:45:07Z"]
                    , Element "category" [("term", "haskell")] []
                    , Element "category" [("term", "long reads")] []
                    ]
            topOf feed
                @?= [ ("title", "Eselsohr")
                    , ("subtitle", "This feed ends on 2100-01-01 at 00:00 UTC.")
                    , ("author", "Eselsohr")
                    , ("updated", "2026-01-02T13:45:07Z")
                    ]
        , testCase "a feed without articles is complete" . withReader $ \_ reader -> do
            feed <- openAt reader "/feed"
            (entriesOf feed, lookup "updated" (topOf feed)) @?= ([], Just "1970-01-01T00:00:00Z")
        , testCase "it lists the newest 50 articles, read or not, whatever page or list the address names" . withReader $ \owner reader -> do
            store owner [setReadState (if even number then Read else Unread) (numberedArticle number) | number <- [1 .. 60]]
            feed <- openAt reader "/feed"
            entriesOf feed @?= ["Article " <> Text.show number | number <- [60, 59 .. 11 :: Int]]
            length (nub (entryIdentifiers feed)) @?= 50
            exchangeBody feed `assertMissing` "nread"
            forM_ ["?all", "?page=2", "?all&page=2&article=x", "?tag=", "?search=%FF"] $ \query -> openAt reader ("/feed" <> query) >>= assertSameResponse feed
        , testCase "a tag and a text limit it, and appear in its title" . withReader $ \owner reader -> do
            store owner [(if even number then tagged "even" else id) (numberedArticle number) | number <- [1 .. 12]]
            forM_
                [ ("?tag=even&search=article+1", ["Article 12", "Article 10"], "Eselsohr, search article 1, tag even")
                , ("?tag=Even&page=3", ["Article " <> Text.show number | number <- [12, 10 .. 2 :: Int]], "Eselsohr, tag even")
                , ("?search=missing", [], "Eselsohr, search missing")
                ]
                $ \(query, titles, title) -> do
                    feed <- openAt reader ("/feed" <> query)
                    (query, entriesOf feed, lookup "title" (topOf feed)) @?= (query, titles, Just title)
        , testCase "its identifier depends on the collection and the limits, but not on the link" . withReader $ \owner reader -> do
            another <- addLink owner (permitting [ReadArticles]){until = day 400}
            foreigner <- anotherOwner owner >>= (`addLink` permitting [ReadArticles])
            store owner [numberedArticle 1]
            let identifier query holder = concatMap (map content . identifiers) . elements ["feed"] . treeOf <$> openAt holder ("/feed" <> query)
            [first, second] <- mapM (identifier "") [reader, another]
            first @?= second
            different <- sequence [identifier "?tag=a" reader, identifier "?tag=b" reader, identifier "?search=a" reader, identifier "" foreigner]
            length (nub (first : different)) @?= 5
        , testCase "an edited article keeps its identifier" . withReader $ \owner reader -> do
            store owner [numberedArticle 1]
            before <- openAt reader "/feed"
            submit owner "edit" [("edition", identifierOf (numberedArticle 1) <> ".0"), ("title", "Changed")] >>= assertStatus 303
            after <- openAt reader "/feed"
            entriesOf after @?= ["Changed"]
            entryIdentifiers after @?= entryIdentifiers before
        , testCase "it contains neither its address nor an identifier or a secret of the link and its article" . withReader $ \owner reader -> do
            store owner [numberedArticle 1]
            soon <- addLink owner (permitting [ReadArticles]){until = day 7}
            forM_ [(reader, ""), (reader, "?tag=a"), (soon `at` day 0, "")] $ \(holder, query) -> do
                feed <- openAt holder ("/feed" <> query)
                feed `lacks` (["/b/", "v2.", renderCollectionId (collectionOf owner), identifierOf (numberedArticle 1)] <> Text.splitOn "." (Text.drop 3 (bearerOf holder)))
                -- Each identifier is a hash with 256 bits, so it can’t contain another one.
                forM_ (map content (elements ["id"] (treeOf feed))) $ \identifier -> (Text.length <$> Text.stripPrefix "ni:///sha-256;" identifier) @?= Just 43
                [attribute "href" link | (link, around) <- elementsIn ["link"] (treeOf feed), length around == 1] @?= [Just "https://eselsohr.example/"]
        , testProperty "titles and tags with any characters give a feed that XML permits and that shows them" . forAll (listOf1 ((,) <$> valueOf mkTitle <*> valueOf mkTag)) $ \values -> ioProperty . withReader $ \owner reader -> do
            store owner [tagged (renderTag tag) (numberedArticle number){articleTitle = title} | (number, (title, tag)) <- zip [1 ..] values]
            feed <- openAt reader "/feed"
            let newest = take 50 (reverse values)
            pure . conjoin $
                [ filter (not . permitted) (Text.unpack (decodeUtf8 (exchangeBody feed))) === ""
                , entriesOf feed === map (Text.map replaced . renderTitle . fst) newest
                , mapMaybe (attribute "term") (elements ["category"] (treeOf feed)) === map (Text.map replaced . renderTag . snd) newest
                ]
        ]
  where
    valueOf :: (Text -> Either problem value) -> Gen value
    valueOf make = (Text.pack <$> listOf1 (oneof [arbitrary, QuickCheck.elements "<>&\"'\xFFFE\xFFFF\x202E]"])) `suchThatMap` (either (const Nothing) Just . make)
    -- XML 1.0 permits all other characters that Text can contain.
    permitted c = (ord c >= 0x20 || c `elem` ("\t\n\r" :: String)) && c `notElem` ("\xFFFE\xFFFF" :: String)
    replaced c = if c `elem` ("\xFFFE\xFFFF" :: String) then '\xFFFD' else c

endTests :: TestTree
endTests =
    testGroup
        "End"
        [ testCase "an entry announces the end from seven days before, always with the same text and time" . withOwner $ \owner -> do
            store owner [numberedArticle 1]
            reader <- addLink owner (permitting [ReadArticles]){until = day 100}
            early <- openAt (reader `withClock` pure (day 92)) "/feed"
            entriesOf early @?= ["Article 1"]

            announced <- forM [93, 95, 99] $ \number -> openAt (reader `at` day number) "/feed"
            map entriesOf announced @?= replicate 3 ["This feed ends on 2026-04-11 at 00:00 UTC", "Article 1"]
            length (nub (map exchangeBody announced)) @?= 1
            forM_ (take 1 announced) $ \feed -> do
                lookup "updated" (topOf feed) @?= Just "2026-04-04T00:00:00Z"
                [identifier, another] <- pure (entryIdentifiers feed)
                assertBool "both entries have the same identifier" (identifier /= another)
                [children | Element "entry" _ children <- elements ["entry"] (treeOf feed), identifier `elem` map content children]
                    @?= [
                            [ Element "id" [] [Content identifier]
                            , Element "title" [] [Content "This feed ends on 2026-04-11 at 00:00 UTC"]
                            , Element "updated" [] [Content "2026-04-04T00:00:00Z"]
                            , Element "content" [] [Content "Its link expires then. To continue, subscribe to another link to this collection, or ask the person who sent you this one."]
                            ]
                        ]
            openAt (reader `at` day 100) "/feed" >>= assertDenied
        , testCase "another deadline gives another entry" . withOwner $ \owner -> do
            feeds <- forM [day 10, day 11] $ \deadline -> do
                reader <- addLink owner (permitting [ReadArticles]){until = deadline}
                openAt (reader `at` day 9) "/feed"
            length (nub (concatMap entryIdentifiers feeds)) @?= 2
        ]

repetitionTests :: TestTree
repetitionTests =
    testGroup
        "Repeated requests"
        [ testCase "a feed reader that names the current ETag gets no feed again until it changes" . withReader $ \owner holder -> do
            let reader = holder `at` day 2
            empty <- openAt (holder `at` day 1) "/feed" >>= tagOf
            polling reader empty >>= assertStatus 304

            store owner [numberedArticle 1]
            first <- openAt (holder `at` day 1) "/feed"
            tag <- tagOf first

            forM_ [tag, "W/" <> tag, "\"other\", " <> tag, "*"] $ \known -> do
                same <- polling reader known
                (exchangeStatus same, exchangeBody same) @?= (304, "")
                exchangeHeaders same @?= filter ((`notElem` ["Content-Type", "Content-Length"]) . fst) (exchangeHeaders first)
            forM_ ["\"other\"", "", "W/", "\"" <> tag, empty] $ polling reader >=> assertSameResponse first

            store owner [numberedArticle 2]
            polling reader tag >>= (@?= ["Article 2", "Article 1"]) . entriesOf
        , testCase "an ETag gives a revoked link nothing" . withReader $ \_ reader -> do
            tag <- openAt reader "/feed" >>= tagOf
            removeLink reader
            forM_ [tag, "*"] $ polling reader >=> assertDenied
        , testCase "a busy or corrupt collection gives an error page, whatever ETag the feed reader names" . withReader $ \owner reader -> do
            storeCorrupt owner (numberedArticle 1)
            holdExclusive owner $ polling reader "*" >>= assertBusy
            polling reader "*" >>= assertStatus 500
        , testCase "only If-None-Match leads to a response without the feed" . withReader $ \_ reader -> do
            tag <- openAt reader "/feed" >>= tagOf
            respond reader (requestTo reader "/feed"){requestHeaders = [("If-Match", tag), ("If-None-Match", "")]} >>= assertStatus 200
        , testCase "no page has an ETag" . withOwner $ \owner -> do
            page <- polling owner "*"
            (exchangeStatus page, lookup "ETag" (exchangeHeaders page)) @?= (200, Nothing)
        ]

polling :: Holder -> ByteString -> IO Exchange
polling holder known = respond holder (requestTo holder "/feed"){requestHeaders = [("If-None-Match", known)]}

tagOf :: Exchange -> IO ByteString
tagOf feed = case lookup "ETag" (exchangeHeaders feed) of
    Just tag | "\"" `ByteString.isPrefixOf` tag, "\"" `ByteString.isSuffixOf` tag -> pure tag
    found -> assertFailure ("the feed has the ETag " <> show found)

-- | An owner, and somebody with a link that only allows reading.
withReader :: (Holder -> Holder -> IO a) -> IO a
withReader use = withOwner $ \owner -> addLink owner (permitting [ReadArticles]) >>= use owner

treeOf :: Exchange -> [Node]
treeOf feed = case parseFeed (exchangeBody feed) of
    tree@[Element "feed" [("xmlns", "http://www.w3.org/2005/Atom")] _] -> tree
    _ -> error "the document is no Atom feed"

-- | The titles of all entries.
entriesOf :: Exchange -> [Text]
entriesOf feed = [content title | (title, Element "entry" _ _ : _) <- elementsIn ["title"] (treeOf feed)]

entryIdentifiers :: Exchange -> [Text]
entryIdentifiers feed = concatMap (map content . identifiers) (elements ["entry"] (treeOf feed))

identifiers :: Node -> [Node]
identifiers = \case
    Element _ _ children -> [child | child@(Element "id" _ _) <- children]
    Content _ -> []

-- | The texts of a feed itself, except its identifier.
topOf :: Exchange -> [(Text, Text)]
topOf feed = [(name, content child) | Element "feed" _ children <- treeOf feed, child@(Element name _ _) <- children, name `notElem` ["id", "link", "entry"]]
