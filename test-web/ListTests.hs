{- |
Module      : ListTests
Description : Tests of the lists and pages of articles that a query selects, through the whole application

A holder without ReadArticles must get the same responses whatever the collection contains and the query says.
Generated queries show that nothing except the view reaches the location of a redirect.
-}
module ListTests (listTests) where

import ArticleForms
import Control.Monad (forM, forM_, zipWithM_, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isDigit)
import Data.List (nub, partition)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Eselsohr.Article (Article (..), ArticleState (..), setReadState)
import Eselsohr.Capability (Permission (..))
import Eselsohr.Listing (View (..), unlimited)
import Eselsohr.Web.View (parseView)
import Holders
import Markup
import Network.HTTP.Types (Query, parseQuery, renderQuery)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, arbitrary, choose, conjoin, counterexample, forAll, ioProperty, listOf, oneof, testProperty, (===))
import Test.Tasty.QuickCheck qualified as QuickCheck
import WebFixtures

listTests :: TestTree
listTests = testGroup "Lists and pages" [selectionTests, submissionTests, blindTests]

selectionTests :: TestTree
selectionTests =
    testGroup
        "Queries"
        [ testCase "the query selects the unread or all articles and an existing page" . withOwner $ \owner -> do
            store owner [setReadState (if number <= 60 then Read else Unread) (numberedArticle number) | number <- [1 .. 120]]
            forM_
                [ ("", 120)
                , ("?page=2", 70)
                , ("?all", 120)
                , ("?all&page=2", 70)
                , ("?page=9&all=no", 20)
                , ("?added&all&page=2", 70)
                , ("?all&page=0", 120)
                , ("?all&page=-1", 120)
                , ("?all&page=x&page=2", 120)
                , ("?page=99999999999999999999999&utm_source=all", 70)
                ]
                $ \(query, newest) -> do
                    page <- openAt owner query
                    assertStatus 200 page
                    (query, take 1 (articleTitles page)) @?= (query, numbered [newest])
        , testCase "a tag in the query limits both lists, but neither the add form nor the page that deletes the collection" . withOwner $ \owner -> do
            store owner [(if number <= 60 then tagged "Long reads" else id) (setReadState (if number == 1 then Read else Unread) (numberedArticle number)) | number <- [1 .. 120]]
            openAt owner "/delete-collection?tag=unknown" >>= (`contains` ["120 articles"])
            forM_
                [ ("?tag=long+reads", [60, 59 .. 11], ["Unread (59)", "All (60)"])
                , ("?all&tag=LONG%20READS&page=2", [10, 9 .. 1], ["Unread (59)", "All (60)"])
                , ("?tag=long", [], ["Unread (0)", "All (0)"])
                , ("?tag=", [120, 119 .. 71], ["Unread (119)", "All (120)"])
                ]
                $ \(query, numbers, lists) -> do
                    page <- openAt owner query
                    (query, articleTitles page, listsOn page) @?= (query, numbered numbers, lists)
                    page `contains` ["<summary>Add an article</summary>"]
        , testCase "a text in the query limits both lists, and beside a tag both do" . withOwner $ \owner -> do
            let titled number = if number `elem` [5, 15] then article number ("Über Straßen " <> Text.show number) else numberedArticle number
            store owner [(if even number then tagged "even" else id) (setReadState (if number == 5 then Read else Unread) (titled number)) | number <- [1 .. 120]]
            forM_
                [ ("?search=%C3%BCBER+strasse", ["Über Straßen 15"], ["Unread (1)", "All (2)"])
                , ("?all&search=%C3%BCber", ["Über Straßen 15", "Über Straßen 5"], ["Unread (1)", "All (2)"])
                , ("?search=example.com%2F11", numbered ([119, 118 .. 110] <> [11]), ["Unread (11)", "All (11)"])
                , ("?search=Article+11&tag=even", numbered [118, 116 .. 110], ["Unread (5)", "All (5)"])
                , ("?search=missing", [], ["Unread (0)", "All (0)"])
                ]
                $ \(query, titles, lists) -> do
                    page <- openAt owner query
                    (query, articleTitles page, listsOn page) @?= (query, titles, lists)
                    page `contains` ["<summary>Add an article</summary>"]
        , testCase "a holder of one read article sees it without lists, pages, or counts, whatever the query is" . withOwner $ \owner -> do
            store owner (map (setReadState Read . numberedArticle) [1, 2])
            holder <- addLink owner (permitting [ReadArticles]){onlyFor = Just (numberedArticle 1)}
            page <- open holder
            articleTitles page @?= numbered [1]
            page `lacks` ["<nav", "Unread (", "All (", "Page 1"]
            forM_ ["?all", "?page=2", "?all&page=2", "?tag=unknown", "?search=unknown"] $ openAt holder >=> assertSameResponse page
        ]

submissionTests :: TestTree
submissionTests =
    testGroup
        "Submissions"
        [ testCase "the message about a stored URL links to the page with its article" . withOwner $ \owner -> do
            store owner (map (setReadState Read . numberedArticle) [1 .. 120])
            rejected <- submit owner "add" [("url", "https://example.com/3"), ("title", "Submitted")]
            assertStatus 409 rejected
            [(attribute "href" link, content link) | (link, around) <- elementsIn ["a"] (pageOf rejected), Just "url-problem" `elem` map (attribute "id") around]
                @?= [(Just ("/b/" <> bearerOf owner <> "?all&page=3#" <> anchorOf (articleId (numberedArticle 3))), "Article 3")]
            openAt owner "?all&page=3" >>= (@?= numbered [20, 19 .. 1]) . articleTitles
        , testCase "a rejected edit shows its form, also for an article that another page or list contains" . withOwner $ \owner -> do
            store owner [setReadState (if number == 1 then Read else Unread) (numberedArticle number) | number <- [1 .. 60]]
            forM_ [(1, "All articles, page 2 of 2"), (2, "Unread articles, page 2 of 2"), (60, "Unread articles, page 1 of 2")] $ \(number, title) -> do
                let target = numberedArticle number
                stale <- submit owner "edit" (edit target "7" "Submitted")
                assertStatus 409 stale
                assertForm stale target "0" "Submitted"
                contents ["title"] (pageOf stale) @?= ["Not saved: " <> title <> " - Eselsohr"]
                invalid <- submit owner "edit" (edit target "0" "")
                assertStatus 422 invalid
                assertProblems invalid target ["The title must contain text"]
        , testCase "a rejected addition shows the first page of the submitted list, and an edit of a missing article the submitted page" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 120])
            forM_ [("?page=2", "Unread articles"), ("?all&page=2", "All articles")] $ \(query, list) -> do
                addition <- submit owner ("add" <> query) [("url", ""), ("title", "")]
                (exchangeStatus addition, contents ["title"] (pageOf addition)) @?= (422, ["Not saved: " <> list <> ", page 1 of 3 - Eselsohr"])
                forM_ [("edit", edit missing "0" "New"), ("state", mark missing "0" "read")] $ \(kind, fields) -> do
                    response <- submit owner (kind <> query) fields
                    (exchangeStatus response, contents ["title"] (pageOf response)) @?= (409, ["Not saved: " <> list <> ", page 2 of 3 - Eselsohr"])
        , testProperty "a redirect contains the list, its limits, and the page number of the query and nothing else" . forAll generatedQuery $ \query -> ioProperty . withOwner $ \owner -> do
            let target = article 1 "Target"
                shown = parseView query
            store owner [target]
            blind <- addLink owner (permitting [AddArticles, DeleteArticles])
            fmap conjoin
                . forM
                    [ (owner, "add", [("url", "https://example.com/new"), ("title", "New")])
                    , (blind, "add", [("url", "https://example.com/another"), ("title", "New")])
                    , (owner, "edit", edit target "0" "Target")
                    , (owner, "state", mark target "0" "unread")
                    , (owner, "delete", [("article", identifierOf missing)])
                    , (blind, "delete", [("article", identifierOf missing)])
                    ]
                $ \(holder, kind, fields) -> do
                    response <- submit holder (kind <> decodeUtf8 (renderQuery True query)) fields
                    let suffix = lookup "Location" (exchangeHeaders response) >>= ByteString.stripPrefix ("/b/" <> encodeUtf8 (bearerOf holder))
                        expected = if kind == "add" then unlimited (viewFilter shown) 1 else shown
                    pure . counterexample (show (kind, suffix)) $
                        (exchangeStatus response, parseView . parseQuery <$> suffix, maybe False (onlyView (["added" | kind == "add"] <> ["all"])) suffix) === (303, Just expected, True)
        ]

blindTests :: TestTree
blindTests =
    testGroup
        "Holders who can’t read"
        [ testCase "a query reveals nothing" . withOwner $ \owner -> do
            holders <- mapM (addLink owner . permitting) [[AddArticles], allBut [ReadArticles]]
            empty <- mapM open holders
            store owner [(if even number then tagged "even" else id) (numberedArticle number) | number <- [1 .. 60]]
            forM_ (zip holders empty) $ \(holder, page) ->
                forM_ ["", "?all", "?all&page=2", "?page=2", "?tag=even", "?tag=unknown", "?search=article", "?search=unknown", "?tag=even&search=article"] $
                    openAt holder >=> assertSameResponse page
        , testCase "the pages and the responses to edits, deletions, invalid additions, and requests for links that read are the same with and without articles" . withOwner $ \owner -> do
            holders <- mapM (addLink owner . permitting) [[AddArticles], [AddArticles, Delegate], allBut [ReadArticles]]
            let target = numberedArticle 1
                addresses = [path <> query | path <- ["", "/add", "/edit", "/state", "/delete", "/link"], query <- ["", "?added", "?all&page=2", "?tag=tag+1", "?search=article", "?article=" <> identifierOf target]]
                reading scope = [("permission", "add read"), ("scope", scope), ("days", "7")]
                submissions =
                    [ ("edit", edit target "0" "New")
                    , ("edit", edit target "7" "")
                    , ("edit", editTags target "0" "new")
                    , ("state", mark target "0" "read")
                    , ("add", [("url", ""), ("title", "")])
                    , ("link", reading "collection")
                    , ("link", reading (identifierOf target))
                    , ("delete", [("article", identifierOf target)])
                    ]
                answers = concat <$> forM holders (\holder -> (<>) <$> mapM (openAt holder) addresses <*> mapM (uncurry (submit holder)) submissions)

            empty <- answers
            store owner [tagged ("tag " <> Text.show number) (numberedArticle number) | number <- [1 .. 60]]
            filled <- answers
            zipWithM_ assertSameResponse empty filled
        ]

missing :: Article
missing = article 999 "Missing"

-- | The titles of these numbered articles.
numbered :: [Int] -> [Text]
numbered = map (("Article " <>) . Text.show)

-- | The links to both lists, with the number of articles in each.
listsOn :: Exchange -> [Text]
listsOn response = contents ["a"] (take 1 (elements ["nav"] (pageOf response)))

-- | Queries of a view with other names and values, some of which would lead elsewhere if a redirect contained them.
generatedQuery :: Gen Query
generatedQuery = listOf ((,) <$> oneof [QuickCheck.elements ["all", "tag", "search", "page"], hostile] <*> oneof [pure Nothing, Just <$> hostile, Just . Char8.pack . show <$> choose (0, 200 :: Int)])
  where
    hostile = oneof [QuickCheck.elements ["", "goto", "added", "https://evil.example/", "2&goto=//evil.example", "2#fragment", "2\r\nSet-Cookie: a=b", "\xff"], encodeUtf8 . Text.pack <$> arbitrary]

{- | Whether a query has only these names without a value, a tag, a searched text, and a page number, each at most once.
The texts have no character that needs an encoding, and the number has its shortest form.
-}
onlyView :: [ByteString] -> ByteString -> Bool
onlyView flags query = case ByteString.stripPrefix "?" query of
    Nothing -> ByteString.null query
    Just parameters ->
        let (numbers, others) = partition ("page=" `ByteString.isPrefixOf`) (Char8.split '&' parameters)
            (tags, untagged) = partition ("tag=" `ByteString.isPrefixOf`) others
            (searched, names) = partition ("search=" `ByteString.isPrefixOf`) untagged
         in all (`elem` flags) names
                && names == nub names
                && all ((<= 1) . length) [numbers, tags, searched]
                && all (shortest . ByteString.drop 5) numbers
                && all (Char8.all (`elem` unreserved)) (map (ByteString.drop 4) tags <> map (ByteString.drop 7) searched)
  where
    unreserved = "%-._~" <> ['0' .. '9'] <> ['a' .. 'z'] <> ['A' .. 'Z']
    shortest number = Char8.all isDigit number && not (ByteString.null number) && Char8.take 1 number /= "0"
