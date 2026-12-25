{- |
Module      : BearerPageTests
Description : Tests of the bearer page and its edit and deletion forms through the whole application

Each test creates real collections in a temporary directory, adds grants and articles through SQLite, and requests pages from the application in process, so the bearer is parsed, bound, and checked by the protected operations as in production.
One test serves the owner page over a real listener to check its headers and HEAD.
'bearerPageTests' cover the owner, a single-article reader, an add-only contributor, a delete-only holder, two collections that share an article identifier, invalid locators, escaping, and the responses to a busy or corrupt collection.

'listTests' request both lists and their pages, and check that the query changes nothing for a holder of one article or without ReadArticles.
For a holder without ReadArticles, they also compare the pages at every address and the responses to submissions in an empty collection with those in a filled one.
They also submit forms with a query, whose list and page number the response shows, and check with generated queries that nothing else of it reaches the location of a redirect.

'editFormTests' submit edits of the title, the tags, and the read state, and check the redirect, the page of a rejected edit, and the stored article with its revision, which the owner’s page shows.
The rules that these edits share run once for each t'EditForm'.
Every grant that may not edit the article must receive the invalid-link page for each decodable edit.

'deletionFormTests' submit deletions and check the redirect for each scope, the same response for a missing article, that no response shows an article to a holder without ReadArticles, and the invalid-link page for every grant that may not delete the article.
-}
module BearerPageTests
    ( bearerPageTests
    , listTests
    , editFormTests
    , deletionFormTests
    ) where

import Control.Monad (forM, forM_, zipWithM_, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isDigit)
import Data.List (nub, partition)
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Eselsohr.Article (Article (..), ArticleState (..), mkTitle, parseTags, rename, retag, setReadState)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Config (Listener (..))
import Eselsohr.Id (ArticleId, parseArticleId, renderArticleId, renderCollectionId)
import Eselsohr.Listing (View (..), unlimited)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Web.Route (route)
import Eselsohr.Web.Server (securityHeaders, serverSettings)
import Eselsohr.Web.View (parseView)
import Markup
import Network.HTTP.Types (Query, parseQuery, renderSimpleQuery)
import Network.Wai (defaultRequest, pathInfo, queryString)
import Network.Wai.Handler.Warp (testWithApplicationSettings)
import RawHttp (RawResponse (..), exchange, header, request)
import System.Directory (listDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, arbitrary, choose, conjoin, counterexample, forAll, ioProperty, listOf, oneof, testProperty, (===))
import Test.Tasty.QuickCheck qualified as QuickCheck
import WebFixtures

bearerPageTests :: TestTree
bearerPageTests =
    testGroup
        "Bearer page"
        [ testCase "the owner sees every article newest first and the add form" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner articleA "Older article" "https://example.com/older" (day 1)
            _ <- addArticle owner articleB "Newer article" "https://example.com/newer" (day 2)

            page <- runApplication (application ignoreMessages host) (pageRequest (ownerToken owner))
            exchangeStatus page @?= 200
            assertOrder (exchangeBody page) "Newer article" "Older article"
            assertContains (exchangeBody page) ("action=\"/b/" <> encodeUtf8 (ownerToken owner) <> "/add\"")
        , testCase "a real listener serves the owner page with every header, and HEAD without a body" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner articleA "Listed article" "https://example.com/listed" (day 1)
            let path = "/b/" <> encodeUtf8 (ownerToken owner)

            testWithApplicationSettings (serverSettings (Listener "127.0.0.1" 0) ignoreMessages) (pure (application ignoreMessages host)) $ \port -> do
                page <- exchange (fromIntegral port) (request "GET" path [] "")
                head' <- exchange (fromIntegral port) (request "HEAD" path [] "")
                rawStatus page @?= 200
                assertContains (rawBody page) "Listed article"
                forM_ securityHeaders $ \(name, value) -> header name page @?= [value]
                header "Set-Cookie" page @?= []
                (rawStatus head', rawBody head') @?= (200, "")
                header "Content-Length" head' @?= header "Content-Length" page
        , testCase "a single-article reader sees only its article" . withCollections $ \_ host -> do
            owner <- newCollection host
            first' <- addArticle owner articleA "Shared article" "https://example.com/shared" (day 1)
            _ <- addArticle owner articleB "Private article" "https://example.com/private" (day 2)
            reader <- addGrant owner 1 (Set.singleton ReadArticles) (OneArticle (collectionIdentifier owner) first') later

            page <- runApplication (application ignoreMessages host) (pageRequest reader)
            exchangeStatus page @?= 200
            assertContains (exchangeBody page) "Shared article"
            assertMissing (exchangeBody page) "Private article"
            assertMissing (exchangeBody page) "<form"
        , testCase "an add-only contributor sees the add form and nothing about articles" . withCollections $ \_ host -> do
            owner <- newCollection host
            contributor <- addGrant owner 2 (Set.singleton AddArticles) (WholeCollection (collectionIdentifier owner)) later
            empty <- runApplication (application ignoreMessages host) (pageRequest contributor)
            _ <- addArticle owner articleA "Hidden article" "https://example.com/hidden" (day 1)

            page <- runApplication (application ignoreMessages host) (pageRequest contributor)
            exchangeStatus page @?= 200
            assertSameResponse empty page
            assertContains (exchangeBody page) ("action=\"/b/" <> encodeUtf8 contributor <> "/add\"")
            assertMissing (exchangeBody page) "Hidden article"
            assertMissing (exchangeBody page) "example.com"
        , testCase "a delete-only holder of one article sees neither its contents nor its read state" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target article" "https://example.com/target" (day 1)
            holder <- addGrant owner 3 (Set.singleton DeleteArticles) (OneArticle (collectionIdentifier owner) target) later

            page <- runApplication (application ignoreMessages host) (pageRequest holder)
            exchangeStatus page @?= 200
            assertMissing (exchangeBody page) "Target article"
            assertMissing (exchangeBody page) "example.com"
            assertContains (formOf "delete" (exchangeBody page) target) "method=\"post\""

            _ <- submitState host (ownerToken owner) (mark target "0" "read")
            _ <- submitEdit host (ownerToken owner) (edit target "1" "Another title")
            runApplication (application ignoreMessages host) (pageRequest holder) >>= assertSameResponse page
        , testCase "whoever may read an article sees its tags, and nobody else learns of any" . withCollections $ \_ host -> do
            owner <- newCollection host
            let collection = collectionIdentifier owner
                target = articleId (numberedArticle 1)
                shownTo token = runApplication (application ignoreMessages host) (pageRequest token)
                tagsOn page = [map content (elements ["bdi"] [item]) | item <- elements ["li"] (parsePage (exchangeBody page))]
                others = filter (/= ReadArticles) [minBound .. maxBound]
            addArticles owner (map numberedArticle [1 .. 3])
            blind <- sequence [addGrant owner seed (Set.fromList permissions) scope later | (seed, permissions, scope) <- [(1, [AddArticles], WholeCollection collection), (2, others, WholeCollection collection), (3, [DeleteArticles], OneArticle collection target), (4, others, OneArticle collection target)]]
            reader <- addGrant owner 5 (Set.singleton ReadArticles) (WholeCollection collection) later
            guest <- addGrant owner 6 (Set.singleton ReadArticles) (OneArticle collection target) later
            untagged <- mapM shownTo blind

            damage owner "INSERT INTO article_tag (article_id, tag) SELECT id, column2 FROM article JOIN (VALUES ('Article 1', '<script>'), ('Article 1', '\x2069\x202e trains'), ('Article 2', 'economics'), ('Article 2', 'long reads')) ON column1 = title"
            forM_ [ownerToken owner, reader] $ \token -> do
                page <- shownTo token
                tagsOn page @?= [[], ["economics", "long reads"], ["<script>", "\x2069\x202e trains"]]
                assertMissing (exchangeBody page) "<script"
            shownTo guest >>= (@?= [["<script>", "\x2069\x202e trains"]]) . tagsOn
            mapM shownTo blind >>= zipWithM_ assertSameResponse untagged
        , testCase "two collections with the same article identifier show their own articles" . withCollections $ \_ host -> do
            first' <- newCollection host
            second' <- newCollection host
            _ <- addArticle first' articleA "First collection" "https://example.com/first" (day 1)
            _ <- addArticle second' articleA "Second collection" "https://example.com/second" (day 1)

            firstPage <- runApplication (application ignoreMessages host) (pageRequest (ownerToken first'))
            secondPage <- runApplication (application ignoreMessages host) (pageRequest (ownerToken second'))
            assertContains (exchangeBody firstPage) "First collection"
            assertMissing (exchangeBody firstPage) "Second collection"
            assertContains (exchangeBody secondPage) "Second collection"
            assertMissing (exchangeBody secondPage) "First collection"
        , testCase "a query parameter other than the notice changes nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner articleA "Listed article" "https://example.com/listed" (day 1)

            plain <- runApplication (application ignoreMessages host) (pageRequest (ownerToken owner))
            tracked <- runApplication (application ignoreMessages host) (pageRequest (ownerToken owner)){queryString = [("utm_source", Just "added"), ("_method", Just "DELETE")]}
            exchangeStatus tracked @?= 200
            assertSameResponse plain tracked
        , testCase "titles and URLs are escaped" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner articleA "<script>alert(\"x\")</script> & 'quotes'" "https://example.com/?a=1&b=2" (day 1)

            page <- runApplication (application ignoreMessages host) (pageRequest (ownerToken owner))
            assertMissing (exchangeBody page) "<script"
            assertContains (exchangeBody page) "&lt;script&gt;"
            assertContains (exchangeBody page) "href=\"https://example.com/?a=1&amp;b=2\""
            assertMissing (exchangeBody page) "a=1&b=2"
        , testCase "malformed, oversized, unknown, expired, and revoked bearers get the same response" . withCollections $ \path host -> do
            owner <- newCollection host
            expired <- addGrant owner 4 (Set.singleton ReadArticles) (WholeCollection (collectionIdentifier owner)) (day 1)
            revoked <- addGrant owner 5 (Set.singleton ReadArticles) (WholeCollection (collectionIdentifier owner)) later
            removeGrant owner revoked
            unknownSecret <- unknownBearer owner
            before <- listDirectory path

            reference <- runApplication (application ignoreMessages host) (pageRequest "v2.malformed")
            exchangeStatus reference @?= 404
            forM_ [Text.replicate 1000 "A", unknownCollection, unknownSecret, expired, revoked] $ \token -> do
                page <- runApplication (application ignoreMessages host) (pageRequest token)
                (exchangeStatus page, exchangeBody page) @?= (exchangeStatus reference, exchangeBody reference)
            listDirectory path >>= (@?= before)
        , testCase "a busy collection gives 503 with Retry-After for a valid and an unknown secret, and no operator message" . withCollections $ \_ host -> do
            owner <- newCollection host
            unknownSecret <- unknownBearer owner
            (logMessage, logged) <- capturingMessages

            forM_ [ownerToken owner, unknownSecret] $ \token -> do
                page <- holdExclusive owner (runApplication (application logMessage host) (pageRequest token))
                exchangeStatus page @?= 503
                lookup "Retry-After" (exchangeHeaders page) @?= Just "1"
            logged >>= (@?= [])
        , testCase "a corrupt collection gives 500 and an operator message naming the collection" . withCollections $ \_ host -> do
            owner <- newCollection host
            corruptArticle owner articleA (day 1)
            (logMessage, logged) <- capturingMessages

            page <- runApplication (application logMessage host) (pageRequest (ownerToken owner))
            exchangeStatus page @?= 500
            messages <- logged
            messages @?= ["Collection " <> renderCollectionId (collectionIdentifier owner) <> " has corrupt data."]
            assertBool "the bearer reached a message" (not (any (Text.isInfixOf (Text.takeWhileEnd (/= '.') (ownerToken owner))) messages))
        ]
  where
    unknownCollection = "v2.Ej5FZ-ibQtOkVkJmFBdAAA.AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8"

listTests :: TestTree
listTests =
    testGroup
        "Lists and pages"
        [ testCase "the query selects the unread or all articles and an existing page" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner [setReadState (if number <= 60 then Read else Unread) (numberedArticle number) | number <- [1 .. 120]]

            forM_ [("", 120), ("?page=2", 70), ("?all", 120), ("?all&page=2", 70), ("?page=9&all=no", 20), ("?added&all&page=2", 70), ("?all&page=0", 120), ("?all&page=-1", 120), ("?all&page=x&page=2", 120), ("?page=99999999999999999999999&utm_source=all", 70)] $ \(query, newest) -> do
                page <- pageWithQuery host (ownerToken owner) query
                exchangeStatus page @?= 200
                (query, take 1 (articleTitles page)) @?= (query, ["Article " <> Text.show (newest :: Int)])
        , testCase "a tag in the query limits both lists, but neither the add form nor the page that deletes the collection" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner [(if number <= 60 then retag (valid (parseTags "Long reads")) else id) (setReadState (if number == 1 then Read else Unread) (numberedArticle number)) | number <- [1 .. 120]]
            deletion <- runApplication (application ignoreMessages host) (pageRequest (ownerToken owner)){pathInfo = ["b", ownerToken owner, "delete-collection"], queryString = parseQuery "?tag=unknown"}
            assertContains (exchangeBody deletion) "120 articles"

            forM_ [("?tag=long+reads", [60, 59 .. 11], 59, 60), ("?all&tag=LONG%20READS&page=2", [10, 9 .. 1], 59, 60), ("?tag=long", [], 0, 0), ("?tag=", [120, 119 .. 71], 119, 120)] $ \(query, numbers, unread, every) -> do
                page <- pageWithQuery host (ownerToken owner) query
                (query, articleTitles page) @?= (query, ["Article " <> Text.show number | number <- numbers :: [Int]])
                [content link | nav <- take 1 (elements ["nav"] (parsePage (exchangeBody page))), link <- elements ["a"] [nav]] @?= ["Unread (" <> Text.show (unread :: Int) <> ")", "All (" <> Text.show (every :: Int) <> ")"]
                assertContains (exchangeBody page) "<summary>Add an article</summary>"
        , testCase "a text in the query limits both lists, and beside a tag both do" . withCollections $ \_ host -> do
            owner <- newCollection host
            let titled number = if number `elem` [5, 15] then rename (valid (mkTitle ("Über Straßen " <> Text.show number))) else id
            addArticles owner [(if even number then retag (valid (parseTags "even")) else id) (titled number (setReadState (if number == 5 then Read else Unread) (numberedArticle number))) | number <- [1 .. 120]]

            forM_ [("?search=%C3%BCBER+strasse", ["Über Straßen 15"], 1, 2), ("?all&search=%C3%BCber", ["Über Straßen 15", "Über Straßen 5"], 1, 2), ("?search=example.com%2F11", ["Article " <> Text.show number | number <- [119, 118 .. 110 :: Int] <> [11]], 11, 11), ("?search=Article+11&tag=even", ["Article 118", "Article 116", "Article 114", "Article 112", "Article 110"], 5, 5), ("?search=missing", [], 0, 0)] $ \(query, titles, unread, every) -> do
                page <- pageWithQuery host (ownerToken owner) query
                (query, articleTitles page) @?= (query, titles)
                [content link | nav <- take 1 (elements ["nav"] (parsePage (exchangeBody page))), link <- elements ["a"] [nav]] @?= ["Unread (" <> Text.show (unread :: Int) <> ")", "All (" <> Text.show (every :: Int) <> ")"]
                assertContains (exchangeBody page) "<summary>Add an article</summary>"
        , testCase "the message about a stored URL links to the page with its article" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map (setReadState Read . numberedArticle) [1 .. 120])

            rejected <- submitForm "add" ignoreMessages host (ownerToken owner) [("url", "https://example.com/3"), ("title", "Submitted")]
            exchangeStatus rejected @?= 409
            let page = "/b/" <> ownerToken owner <> "?all&page=3"
            [(attribute "href" link, content link) | (link, around) <- elementsIn ["a"] (parsePage (exchangeBody rejected)), Just "url-problem" `elem` map (attribute "id") around]
                @?= [(Just (page <> "#" <> anchorOf (articleId (numberedArticle 3))), "Article 3")]
            opened <- pageWithQuery host (ownerToken owner) "?all&page=3"
            articleTitles opened @?= ["Article " <> Text.show number | number <- [20, 19 .. 1 :: Int]]
        , testCase "a rejected edit shows its form, also for an article that another page or list contains" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner [setReadState (if number == 1 then Read else Unread) (numberedArticle number) | number <- [1 .. 60]]

            forM_ [(1, "All articles, page 2 of 2"), (2, "Unread articles, page 2 of 2"), (60, "Unread articles, page 1 of 2")] $ \(number, title) -> do
                let target = articleId (numberedArticle number)
                stale <- submitEdit host (ownerToken owner) (edit target "7" "Submitted")
                exchangeStatus stale @?= 409
                assertForm (exchangeBody stale) target "0" "Submitted"
                pageTitle stale @?= "Not saved: " <> title <> " - Eselsohr"
                invalid <- submitEdit host (ownerToken owner) (edit target "0" "")
                exchangeStatus invalid @?= 422
                assertMessage (exchangeBody invalid) target "The title must contain text"
        , testCase "a rejected addition shows the first page of the submitted list, and an edit of a missing article the submitted page" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 120])

            forM_ [("?page=2", "Unread articles"), ("?all&page=2", "All articles")] $ \(query, list) -> do
                addition <- submitWith (parseQuery query) "add" ignoreMessages host (ownerToken owner) [("url", ""), ("title", "")]
                (exchangeStatus addition, pageTitle addition) @?= (422, "Not saved: " <> list <> ", page 1 of 3 - Eselsohr")
                forM_ [("edit", edit missingArticle "0" "New"), ("state", mark missingArticle "0" "read")] $ \(verb, fields) -> do
                    missing <- submitWith (parseQuery query) verb ignoreMessages host (ownerToken owner) fields
                    (exchangeStatus missing, pageTitle missing) @?= (409, "Not saved: " <> list <> ", page 2 of 3 - Eselsohr")
        , testProperty "a redirect contains the list, its limits, and the page number of the query and nothing else" . forAll generatedQuery $ \query -> ioProperty . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            blind <- addGrant owner 1 (Set.fromList [AddArticles, DeleteArticles]) (WholeCollection (collectionIdentifier owner)) later

            let addition token = ("add", token, [("url", "https://example.com/" <> token), ("title", "New")])
                edits = [("edit", ownerToken owner, edit target "0" "Target"), ("state", ownerToken owner, mark target "0" "unread")]
                deletions = [("delete", token, [("article", renderArticleId missingArticle)]) | token <- [ownerToken owner, blind]]
            fmap conjoin . forM (map addition [ownerToken owner, blind] <> edits <> deletions) $ \(verb, token, fields) -> do
                response <- submitWith query verb ignoreMessages host token fields
                let suffix = lookup "Location" (exchangeHeaders response) >>= ByteString.stripPrefix ("/b/" <> encodeUtf8 token)
                    shown = parseView query
                    expected = if verb == "add" then unlimited (viewFilter shown) 1 else shown
                pure . counterexample (show (verb, suffix)) $
                    (exchangeStatus response, parseView . parseQuery <$> suffix, maybe False (onlyView (["added" | verb == "add"] <> ["all"])) suffix) === (303, Just expected, True)
        , testCase "a holder of one read article sees it without lists, pages, or counts, whatever the query is" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map (setReadState Read . numberedArticle) [1, 2])
            holder <- addGrant owner 1 (Set.singleton ReadArticles) (OneArticle (collectionIdentifier owner) (articleId (numberedArticle 1))) later

            page <- pageWithQuery host holder ""
            articleTitles page @?= ["Article 1"]
            mapM_ (assertMissing (exchangeBody page)) ["<nav", "Unread (", "All (", "Page 1"]
            forM_ ["?all", "?page=2", "?all&page=2", "?tag=unknown", "?search=unknown"] $ pageWithQuery host holder >=> assertSameResponse page
        , testCase "a query reveals nothing to a holder without ReadArticles" . withCollections $ \_ host -> do
            owner <- newCollection host
            let whole = WholeCollection (collectionIdentifier owner)
            holders <- sequence [addGrant owner seed (Set.fromList permissions) whole later | (seed, permissions) <- [(1, [AddArticles]), (2, filter (/= ReadArticles) [minBound .. maxBound])]]
            empty <- mapM (flip (pageWithQuery host) "") holders
            addArticles owner [(if even number then retag (valid (parseTags "even")) else id) (numberedArticle number) | number <- [1 .. 60]]

            forM_ [(holder, page, query) | (holder, page) <- zip holders empty, query <- ["", "?all", "?all&page=2", "?page=2", "?tag=even", "?tag=unknown", "?search=article", "?search=unknown", "?tag=even&search=article"]] $ \(holder, page, query) ->
                pageWithQuery host holder query >>= assertSameResponse page
        , testCase "a holder without ReadArticles gets the same pages, and the same responses to edits, deletions, invalid additions, and requests for links that read, with and without articles" . withCollections $ \_ host -> do
            owner <- newCollection host
            holders <- sequence [addGrant owner seed (Set.fromList permissions) (WholeCollection (collectionIdentifier owner)) later | (seed, permissions) <- [(1, [AddArticles]), (2, [AddArticles, Delegate]), (3, filter (/= ReadArticles) [minBound .. maxBound])]]
            let article = articleId (numberedArticle 1)
                reading scope = [("permission", "add read"), ("scope", scope), ("days", "7")]
                addresses holder = [["b", holder] <> action | action <- [] : map pure ["add", "edit", "state", "delete", "link"]]
                queries = ["", "?added", "?all&page=2", "?tag=tag+1", "?search=article", "?article=" <> encodeUtf8 (renderArticleId article)]
                submissions = [("edit", edit article "0" "New"), ("edit", edit article "7" ""), ("edit", editTags article "0" "new"), ("state", mark article "0" "read"), ("add", [("url", ""), ("title", "")]), ("link", reading "collection"), ("link", reading (renderArticleId article)), ("delete", [("article", renderArticleId article)])]
                answers = forM holders $ \holder -> do
                    pages <- sequence [runApplication (application ignoreMessages host) defaultRequest{pathInfo = address, queryString = parseQuery query} | address <- addresses holder, query <- queries]
                    (pages <>) <$> sequence [submitForm verb ignoreMessages host holder fields | (verb, fields) <- submissions]

            empty <- answers
            addArticles owner [retag (valid (parseTags ("tag " <> Text.show number))) (numberedArticle number) | number <- [1 .. 60]]
            filled <- answers
            zipWithM_ assertSameResponse (concat empty) (concat filled)
        ]
  where
    pageWithQuery host token query = runApplication (application ignoreMessages host) (pageRequest token){queryString = parseQuery query}
    articleTitles page = [content link | link <- elements ["a"] (elements ["li"] (parsePage (exchangeBody page)))]
    pageTitle page = Text.concat (map content (elements ["title"] (parsePage (exchangeBody page))))
    -- Whether a query has only these names without a value, a tag and a searched text without a character that needs an encoding, and a page number in its shortest form, each at most once.
    onlyView flags query = case ByteString.stripPrefix "?" query of
        Nothing -> ByteString.null query
        Just parameters ->
            let (numbers, others) = partition ("page=" `ByteString.isPrefixOf`) (Char8.split '&' parameters)
                (tags, untagged) = partition ("tag=" `ByteString.isPrefixOf`) others
                (texts, names) = partition ("search=" `ByteString.isPrefixOf`) untagged
             in all (`elem` flags) names && names == nub names && all ((<= 1) . length) [numbers, tags, texts] && all (shortest . ByteString.drop 5) numbers && all (Char8.all (`elem` unreserved)) (map (ByteString.drop 4) tags <> map (ByteString.drop 7) texts)
    unreserved = "%-._~" <> ['0' .. '9'] <> ['a' .. 'z'] <> ['A' .. 'Z']
    shortest number = Char8.all isDigit number && not (ByteString.null number) && Char8.take 1 number /= "0"

editFormTests :: TestTree
editFormTests = testGroup "Edit forms" (titleFormTests : tagsFormTests : stateFormTests : map sharedFormTests [titleForm, tagsForm, stateForm])

titleFormTests :: TestTree
titleFormTests =
    testGroup
        "Title form"
        [ testCase "the owner changes a title with the listed form" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Old title" "https://example.com/a" (day 1)
            before <- ownerPage host owner
            assertContains before ("action=\"/b/" <> encodeUtf8 (ownerToken owner) <> "/edit?all#" <> encodeUtf8 (anchorOf target) <> "\"")
            assertForm before target "0" "Old title"

            response <- submitEdit host (ownerToken owner) (edit target "0" "  New   title ")
            exchangeStatus response @?= 303
            lookup "Location" (exchangeHeaders response) @?= Just ("/b/" <> encodeUtf8 (ownerToken owner))

            after <- ownerPage host owner
            assertForm after target "1" "New title"
            assertMissing after "Old title"
        , testCase "a matching no-op succeeds and keeps the revision" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Same title" "https://example.com/a" (day 1)

            response <- submitEdit host (ownerToken owner) (edit target "0" "Same title")
            exchangeStatus response @?= 303
            page <- ownerPage host owner
            assertForm page target "0" "Same title"
        , testCase "a stale edit gives 409 with the submitted title, which then replaces the shown one" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "First" "https://example.com/a" (day 1)
            _ <- addArticle owner articleB "Other" "https://example.com/b" (day 2)
            _ <- submitEdit host (ownerToken owner) (edit target "0" "Second")

            stale <- submitEdit host (ownerToken owner) (edit target "0" "<b>Third</b>")
            exchangeStatus stale @?= 409
            assertMessage (exchangeBody stale) target "This article changed after you opened the page"
            assertContains (exchangeBody stale) ">Second</a>"
            assertForm (exchangeBody stale) target "1" "&lt;b&gt;Third&lt;/b&gt;"
            assertMissing (exchangeBody stale) "<b>"
            unchanged <- ownerPage host owner
            assertForm unchanged target "1" "Second"

            again <- submitEdit host (ownerToken owner) (edit target "1" "Third")
            exchangeStatus again @?= 303
            replaced <- ownerPage host owner
            assertForm replaced target "2" "Third"
        , testCase "a stale no-op is a conflict" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "First" "https://example.com/a" (day 1)
            _ <- submitEdit host (ownerToken owner) (edit target "0" "Second")

            stale <- submitEdit host (ownerToken owner) (edit target "0" "Second")
            exchangeStatus stale @?= 409
            page <- ownerPage host owner
            assertForm page target "1" "Second"
        , testCase "an invalid title gives 422 and keeps the submitted title and revision" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "First" "https://example.com/a" (day 1)
            other <- addArticle owner articleB "Other" "https://example.com/b" (day 2)
            _ <- submitEdit host (ownerToken owner) (edit target "0" "Second")

            let tooLong = "\"><script>" <> Text.replicate 500 "a"
            rejected <- submitEdit host (ownerToken owner) (edit target "0" tooLong)
            exchangeStatus rejected @?= 422
            assertMessage (exchangeBody rejected) target "The title must contain text"
            assertForm (exchangeBody rejected) target "0" ("&quot;&gt;&lt;script&gt;" <> ByteString.replicate 500 0x61)
            assertForm (exchangeBody rejected) other "0" "Other"
            assertMissing (exchangeBody rejected) "<script"

            empty <- submitEdit host (ownerToken owner) (edit target "1" "")
            exchangeStatus empty @?= 422
            assertMessage (exchangeBody empty) target "The title must contain text"
            assertMissing (formOf "edit" (exchangeBody empty) target) "Second"
            page <- ownerPage host owner
            assertForm page target "1" "Second"
        ]

tagsFormTests :: TestTree
tagsFormTests =
    testGroup
        "Tags in the form for the title"
        [ testCase "a form changes the tags, and an empty field removes them" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Title" "https://example.com/a" (day 1)
            _ <- addArticle owner articleB "Other" "https://example.com/b" (day 2)
            forM_
                [ ("0", "Haskell,  <b>\"&,haskell", "1", ["<b>\"&", "haskell"], "value=\"&lt;b&gt;&quot;&amp;, haskell\"")
                , ("1", "haskell, <B>\"&", "1", ["<b>\"&", "haskell"], "value=\"&lt;b&gt;&quot;&amp;, haskell\"")
                , ("1", "Über", "2", ["über"], "value=\"\195\188ber\"")
                ]
                $ \(expected, tags, resulting, shown, value) -> do
                    response <- submitEdit host (ownerToken owner) (editTags target expected tags)
                    exchangeStatus response @?= 303
                    page <- ownerPage host owner
                    assertForm page target resulting "Title"
                    shownTags page @?= shown
                    assertContains (formOf "edit" page target) value

            _ <- submitEdit host (ownerToken owner) (editTags target "2" " , ")
            page <- ownerPage host owner
            assertForm page target "3" "Title"
            shownTags page @?= []
        , testCase "a form can change the title and the tags at one revision" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Title" "https://example.com/a" (day 1)
            response <- submitEdit host (ownerToken owner) (editBoth target "0" "New" "tag")
            exchangeStatus response @?= 303
            page <- ownerPage host owner
            assertForm page target "1" "New"
            shownTags page @?= ["tag"]
        , testCase "a holder with one permission sees and changes only the title or the tags, and an edit of both is denied" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Title" "https://example.com/a" (day 1)
            _ <- submitEdit host (ownerToken owner) (editTags target "0" "stored")
            let grantFor number permission = addGrant owner number (Set.fromList [ReadArticles, permission]) (WholeCollection (collectionIdentifier owner)) later
                fieldsOf html = [name | (field, around) <- elementsIn ["input"] (parsePage html), Just "edit" <- map (attribute "class") around, Just name <- [attribute "name" field]]
            editor <- grantFor 1 ChangeTitles
            tagger <- grantFor 2 ChangeTags

            shown <- traverse (runApplication (application ignoreMessages host) . pageRequest) [ownerToken owner, editor, tagger]
            map (fieldsOf . exchangeBody) shown @?= [["title", "tags"], ["title"], ["tags"]]
            withUnchangedPage host owner . forM_ [(editor, titleForm), (tagger, tagsForm)] $ \(token, form) ->
                assertDenied form host token [editBoth target "1" title tags | title <- ["Title", "New", ""], tags <- ["stored", "new", Text.replicate 51 "a"]]

            submitEdit host editor (edit target "1" "New") >>= (@?= 303) . exchangeStatus
            submitEdit host tagger (editTags target "2" "new") >>= (@?= 303) . exchangeStatus
            rejected <- submitEdit host tagger (editTags target "2" "newer")
            (exchangeStatus rejected, fieldsOf (exchangeBody rejected)) @?= (409, ["tags"])
            page <- ownerPage host owner
            assertForm page target "3" "New"
            shownTags page @?= ["new"]
        , testCase "invalid tags give 422 and keep the submitted title, tags, and revision" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "First" "https://example.com/a" (day 1)
            _ <- submitEdit host (ownerToken owner) (editTags target "0" "stored")

            withUnchangedPage host owner . forM_ [Text.intercalate "," (map Text.show [1 .. 11 :: Int]), "good, " <> Text.replicate 51 "a", "good, a\1b", Text.replicate 4097 ","] $ \tags -> do
                rejected <- submitEdit host (ownerToken owner) (editBoth target "0" "Second" tags)
                exchangeStatus rejected @?= 422
                assertMessage (exchangeBody rejected) target "Separate the tags by commas"
                assertMissing (exchangeBody rejected) "The title must contain text"
                assertForm (exchangeBody rejected) target "0" "Second"
                -- A page contains no control characters.
                assertContains (formOf "edit" (exchangeBody rejected) target) ("value=\"" <> encodeUtf8 (Text.filter (/= '\1') tags) <> "\"")

            both <- submitEdit host (ownerToken owner) (editBoth target "1" "" "\"><script>\0")
            exchangeStatus both @?= 422
            assertMessages (exchangeBody both) target ["The title must contain text", "Separate the tags by commas"]
            assertContains (formOf "edit" (exchangeBody both) target) "value=\"&quot;&gt;&lt;script&gt;"
        , testCase "stale tags give 409 with the submitted ones, which then replace the shown ones" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Title" "https://example.com/a" (day 1)
            _ <- submitEdit host (ownerToken owner) (editTags target "0" "second")

            stale <- submitEdit host (ownerToken owner) (editTags target "0" "Third")
            exchangeStatus stale @?= 409
            assertMessage (exchangeBody stale) target "This article changed after you opened the page, so your edit was not saved."
            shownTags (exchangeBody stale) @?= ["second"]
            assertForm (exchangeBody stale) target "1" "Title"
            assertContains (formOf "edit" (exchangeBody stale) target) "value=\"Third\""

            _ <- submitEdit host (ownerToken owner) (editTags target "1" "Third")
            replaced <- ownerPage host owner
            shownTags replaced @?= ["third"]
        , testCase "an edit without a field, or with one of them repeated, gives 400" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Title" "https://example.com/a" (day 1)
            _ <- submitEdit host (ownerToken owner) (editTags target "0" "stored")
            withUnchangedPage host owner . forM_ [[], ["title", "title"], ["tags", "tags"], ["title", "tags", "tags"], ["Title"]] $ \names ->
                submitEdit host (ownerToken owner) (take 1 (edit target "1" "") <> map (,"new") names) >>= (@?= 400) . exchangeStatus
        , testCase "the longest title and tags within the limit of a body are validated" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Title" "https://example.com/a" (day 1)
            let longest = Text.replicate 4096 "\x1F434"
            submitEdit host (ownerToken owner) (editBoth target "0" longest longest) >>= (@?= 422) . exchangeStatus
        , testCase "an invalid title gives 422 whatever its article and revision" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)

            missing <- submitEdit host (ownerToken owner) (edit missingArticle "0" "")
            exchangeStatus missing @?= 422
            assertContains (exchangeBody missing) "The article you edited no longer exists."
            outOfRange <- submitEdit host (ownerToken owner) (edit target "9223372036854775808" "")
            exchangeStatus outOfRange @?= 422
        , testCase "an invalid title gets the invalid-link page or 503 if the page with it can’t be shown" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            holder <- addGrant owner 1 (Set.fromList [ReadArticles, ChangeTitles]) (WholeCollection (collectionIdentifier owner)) (day 3)

            -- The description samples the clock first, and both reads of the page follow.
            forM_ [1, 2] $ \samples -> do
                clock <- clockWithSamples samples (day 2) (day 3)
                assertDenied titleForm host{hostClock = clock} holder [edit target "0" ""]
            busy <- holdAfterFirstTransaction owner host $ \held -> submitEdit held (ownerToken owner) (edit target "0" "")
            (exchangeStatus busy, lookup "Retry-After" (exchangeHeaders busy)) @?= (503, Just "1")
        ]

stateFormTests :: TestTree
stateFormTests =
    testGroup
        "Read-state form"
        [ testCase "the owner marks an article read and unread with the listed form" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            other <- addArticle owner articleB "Other" "https://example.com/b" (day 2)
            assertState host owner target "0" "read" "Mark as read"

            response <- submitState host (ownerToken owner) (mark target "0" "read")
            exchangeStatus response @?= 303
            lookup "Location" (exchangeHeaders response) @?= Just ("/b/" <> encodeUtf8 (ownerToken owner))
            assertState host owner target "1" "unread" "Mark as unread"
            assertState host owner other "0" "read" "Mark as read"

            again <- submitState host (ownerToken owner) (mark target "1" "unread")
            exchangeStatus again @?= 303
            assertState host owner target "2" "read" "Mark as read"
        , testCase "a matching no-op succeeds and keeps the revision" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)

            response <- submitState host (ownerToken owner) (mark target "0" "unread")
            exchangeStatus response @?= 303
            assertState host owner target "0" "read" "Mark as read"
        , testCase "a stale edit gives 409 with the stored state and title, also if it would change nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "First" "https://example.com/a" (day 1)
            _ <- addArticle owner articleB "Other" "https://example.com/b" (day 2)
            _ <- submitEdit host (ownerToken owner) (edit target "0" "Second")

            forM_ ["read", "unread"] $ \state -> do
                stale <- submitState host (ownerToken owner) (mark target "0" state)
                exchangeStatus stale @?= 409
                assertContains (exchangeBody stale) "The article below changed after you opened the page, so your last change was not saved. It is now marked as unread."
                assertForm (exchangeBody stale) target "1" "Second"
                assertContains (formOf "state" (exchangeBody stale) target) (editionOf target "1")
                assertState host owner target "1" "read" "Mark as read"
        , testCase "an unknown read state gives 400" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)

            forM_ ["", "Read", "done"] $ \state -> do
                response <- submitState host (ownerToken owner) (mark target "0" state)
                (state, exchangeStatus response) @?= (state, 400)
            assertState host owner target "0" "read" "Mark as read"
        ]

-- | A form that edits a listed article, with what the shared tests need to know about it.
data EditForm = EditForm
    { formName :: String
    , formVerb :: Text
    , formPermission :: Permission
    , formEdit :: ArticleId -> Text -> [(ByteString, Text)]
    -- ^ An edit that changes any article of the tests, at an expected revision.
    , formOffered :: ByteString
    -- ^ What the form of an unread article contains only for a holder with the permission.
    , formEdited :: ByteString
    -- ^ What the form of an article contains only after this edit.
    , formOtherEdits :: ArticleId -> [[(ByteString, Text)]]
    -- ^ Edits of an unread article at revision zero that would not be applied or change nothing.
    }

titleForm, tagsForm, stateForm :: EditForm
titleForm = EditForm "title" "edit" ChangeTitles (\article expected -> edit article expected "New") "name=\"title\"" "value=\"New\"" (\article -> [edit article "1" "New", edit article "0" "", editBoth article "0" "New" "new", editBoth article "0" "New" (Text.replicate 51 "a")])
tagsForm = EditForm "tags" "edit" ChangeTags (\article expected -> editTags article expected "New") "name=\"tags\"" "value=\"new\"" (\article -> [editTags article "1" "new", editTags article "0" "", editTags article "0" (Text.replicate 51 "a"), editBoth article "0" "New" "new"])
stateForm = EditForm "state" "state" ChangeReadState (\article expected -> mark article expected "read") "name=\"read\"" "name=\"unread\"" (\article -> [mark article "1" "read", mark article "0" "unread"])

sharedFormTests :: EditForm -> TestTree
sharedFormTests form =
    testGroup
        ("Rules of the form for the " <> formName form)
        [ testCase "method override and redirect fields are ignored" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)

            response <- submit host (ownerToken owner) (formEdit form target "0" <> [("_method", "DELETE"), ("goto", "https://evil.example/")])
            exchangeStatus response @?= 303
            lookup "Location" (exchangeHeaders response) @?= Just ("/b/" <> encodeUtf8 (ownerToken owner))
            assertEdited host owner target
        , testCase "a grant without Read or the permission gets the invalid-link page for every edit" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            let whole = WholeCollection (collectionIdentifier owner)
                everything = Set.fromList [minBound .. maxBound]
            blind <- addGrant owner 1 (Set.delete ReadArticles everything) whole later
            reader <- addGrant owner 2 (Set.delete (formPermission form) everything) whole later

            let formFor token = flip (formOf (encodeUtf8 (formVerb form))) target . exchangeBody <$> runApplication (application ignoreMessages host) (pageRequest token)
            formFor (ownerToken owner) >>= (`assertContains` formOffered form)
            withUnchangedPage host owner . forM_ [blind, reader] $ \token -> do
                formFor token >>= (`assertMissing` formOffered form)
                assertDenied form host token (editsOf target)
                assertDenied form host token [formEdit form missingArticle "0"]
        , testCase "a one-article holder edits its article and no other" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            other <- addArticle owner articleB "Other" "https://example.com/b" (day 2)
            holder <- addGrant owner 1 (Set.fromList [ReadArticles, formPermission form]) (OneArticle (collectionIdentifier owner) target) later

            withUnchangedPage host owner $ do
                assertDenied form host holder (editsOf other)
                assertDenied form host holder (editsOf missingArticle)
                stale <- submit host holder (formEdit form target "7")
                exchangeStatus stale @?= 409
                assertMissing (exchangeBody stale) "Other"

            before <- ownerPage host owner
            response <- submit host holder (formEdit form target "0")
            exchangeStatus response @?= 303
            assertEdited host owner target
            after <- ownerPage host owner
            forM_ ["edit", "state"] $ \verb -> formOf verb after other @?= formOf verb before other
        , testCase "an edit reaches only the collection of its bearer" . withCollections $ \_ host -> do
            first' <- newCollection host
            second' <- newCollection host
            shared <- addArticle first' articleA "First collection" "https://example.com/a" (day 1)
            _ <- addArticle second' articleA "Second collection" "https://example.com/a" (day 1)
            foreign' <- addArticle second' articleB "Foreign" "https://example.com/b" (day 2)

            withUnchangedPage host second' $ do
                response <- submit host (ownerToken first') (formEdit form shared "0")
                exchangeStatus response @?= 303
                assertEdited host first' shared
                missing <- submit host (ownerToken first') (formEdit form foreign' "0")
                exchangeStatus missing @?= 409
                assertContains (exchangeBody missing) "The article you edited no longer exists."
                assertMissing (exchangeBody missing) "Foreign"
        , testCase "malformed articles and revisions give 400" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            reader <- addGrant owner 1 (Set.singleton ReadArticles) (WholeCollection (collectionIdentifier owner)) later

            withUnchangedPage host owner $ do
                forM_ ["", "-1", "1.0", "x", "9223372036854775808", "99999999999999999999"] $ \number -> do
                    response <- submit host (ownerToken owner) (formEdit form target number)
                    (number, exchangeStatus response) @?= (number, 400)
                let malformed = Text.replace (renderArticleId target) "not-an-article"
                submit host (ownerToken owner) (map (fmap malformed) (formEdit form target "0")) >>= (@?= 400) . exchangeStatus
                assertDenied form host reader [formEdit form target "9223372036854775808"]
        , testCase "unknown, expired, and revoked bearers get the invalid-link page" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            let editor = Set.fromList [ReadArticles, formPermission form]
            expired <- addGrant owner 1 editor (WholeCollection (collectionIdentifier owner)) (day 1)
            revoked <- addGrant owner 2 editor (WholeCollection (collectionIdentifier owner)) later
            removeGrant owner revoked
            unknown <- unknownBearer owner

            withUnchangedPage host owner . forM_ [unknown, expired, revoked] $ \token -> assertDenied form host token (editsOf target)
        , testCase "faults give 503 or 500 and never name the bearer" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            exhausted <- addArticle owner articleB "Exhausted" "https://example.com/b" (day 2)
            exhaustRevision owner exhausted
            broken <- newCollection host
            corruptArticle broken articleA (day 1)
            (logMessage, logged) <- capturingMessages
            let submitLogging = submitForm (formVerb form) logMessage host . ownerToken

            busy <- holdExclusive owner (submitLogging owner (formEdit form target "0"))
            (exchangeStatus busy, lookup "Retry-After" (exchangeHeaders busy)) @?= (503, Just "1")
            writing <- holdWriteLock owner (submitLogging owner (formEdit form target "0"))
            exchangeStatus writing @?= 503
            logged >>= (@?= [])

            forM_ (editsOf target) $ \fields -> do
                corrupt <- submitLogging broken fields
                exchangeStatus corrupt @?= 500
            atLimit <- submitLogging owner (formEdit form exhausted "9223372036854775807")
            exchangeStatus atLimit @?= 500
            let message collection problem = "Collection " <> renderCollectionId (collectionIdentifier collection) <> " " <> problem <> "."
            logged >>= (@?= map (const (message broken "has corrupt data")) (editsOf target) <> [message owner "is unavailable"])
        , testCase "a denied edit gets the same response beside a writer or a corrupt article" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleB "Target" "https://example.com/b" (day 1)
            other <- addArticle owner "123e4567-e89b-42d3-a456-426614174004" "Other" "https://example.com/c" (day 1)
            let whole = WholeCollection (collectionIdentifier owner)
                everything = Set.fromList [minBound .. maxBound]
            blind <- addGrant owner 1 (Set.delete ReadArticles everything) whole later
            reader <- addGrant owner 2 (Set.delete (formPermission form) everything) whole later
            outside <- addGrant owner 3 everything (OneArticle (collectionIdentifier owner) other) later
            revoked <- addGrant owner 4 everything whole later
            removeGrant owner revoked

            let allDenied = forM_ [blind, reader, outside, revoked] $ \token -> assertDenied form host token (editsOf target)
            holdWriteLock owner allDenied
            corruptArticle owner articleA (day 2)
            allDenied
        , testCase "a grant that expires during its edit gets the invalid-link page" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            holder <- addGrant owner 1 (Set.fromList [ReadArticles, formPermission form]) (WholeCollection (collectionIdentifier owner)) (day 3)

            -- Each transaction samples the clock once: the description, the edit, and after a conflict both reads of the page.
            withUnchangedPage host owner . forM_ [("0", 1), ("7", 1), ("7", 2), ("7", 3)] $ \(expected, samples) -> do
                clock <- clockWithSamples samples (day 2) (day 3)
                assertDenied form host{hostClock = clock} holder [formEdit form target expected]
        ]
  where
    submit = submitForm (formVerb form) ignoreMessages
    editsOf article = formEdit form article "0" : formOtherEdits form article
    -- The edit was applied once to an article at revision zero, which both of its forms show.
    assertEdited host owner article = do
        page <- ownerPage host owner
        assertContains (formOf (encodeUtf8 (formVerb form)) page article) (formEdited form)
        forM_ ["edit", "state"] $ \verb -> assertContains (formOf verb page article) (editionOf article "1")

deletionFormTests :: TestTree
deletionFormTests =
    testGroup
        "Deletion form"
        [ testCase "the owner deletes an article with the listed form, and again without a difference" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            other <- addArticle owner articleB "Other" "https://example.com/b" (day 3)
            -- The deletion form of the other article names this one, so that it stays the same.
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174004" "Neighbor" "https://example.com/c" (day 2)
            before <- ownerPage host owner
            assertContains (formOf "delete" before target) "method=\"post\""

            deleted <- submitDeletion host (ownerToken owner) target
            (exchangeStatus deleted, lookup "Location" (exchangeHeaders deleted)) @?= (303, Just ("/b/" <> encodeUtf8 (ownerToken owner)))
            after <- ownerPage host owner
            mapM_ (assertMissing after) ["Target", "https://example.com/a", encodeUtf8 (renderArticleId target)]
            forM_ ["edit", "state", "delete"] $ \verb -> formOf verb after other @?= formOf verb before other

            withUnchangedPage host owner $ submitDeletion host (ownerToken owner) target >>= assertSameResponse deleted
        , testCase "a holder of one article ends at the deletion notice, and its link no longer works" . withCollections $ \_ host ->
            forM_ [[DeleteArticles], [ReadArticles, DeleteArticles]] $ \permissions -> do
                owner <- newCollection host
                target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
                _ <- addArticle owner articleB "Other" "https://example.com/b" (day 2)
                holder <- addGrant owner 1 (Set.fromList permissions) (OneArticle (collectionIdentifier owner) target) later

                page <- runApplication (application ignoreMessages host) (pageRequest holder)
                assertContains (formOf "delete" (exchangeBody page) target) "method=\"post\""
                (logMessage, logged) <- capturingMessages
                deleted <- submitForm "delete" logMessage host holder [("article", renderArticleId target)]
                (exchangeStatus deleted, lookup "Location" (exchangeHeaders deleted), exchangeBody deleted) @?= (303, Just "/deleted", "")
                logged >>= (@?= [])

                notice <- runApplication (application ignoreMessages host) defaultRequest{pathInfo = ["deleted"]}
                exchangeStatus notice @?= 200
                reference <- runApplication (application ignoreMessages host) (pageRequest "v2.malformed")
                runApplication (application ignoreMessages host) (pageRequest holder) >>= assertSameResponse reference
                assertDeletionDenied host holder target
                remaining <- ownerPage host owner
                assertMissing remaining "Target"
                assertContains remaining "Other"
        , testCase "a whole-collection holder without Read can’t tell a stored article from a missing one" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            holder <- addGrant owner 1 (Set.singleton DeleteArticles) (WholeCollection (collectionIdentifier owner)) later

            page <- runApplication (application ignoreMessages host) (pageRequest holder)
            mapM_ (assertMissing (exchangeBody page)) ["<form", "Target", "example.com"]
            missing <- submitDeletion host holder missingArticle
            stored <- submitDeletion host holder target
            (exchangeStatus stored, lookup "Location" (exchangeHeaders stored), exchangeBody stored) @?= (303, Just ("/b/" <> encodeUtf8 holder), "")
            assertSameResponse stored missing
            ownerPage host owner >>= (`assertContains` "No articles yet.")
        , testCase "a deletion ends the links limited to its article and no others" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            other <- addArticle owner articleB "Other" "https://example.com/b" (day 2)
            let reader seed scope = addGrant owner seed (Set.singleton ReadArticles) scope later
            readers <- sequence [reader 1 (OneArticle (collectionIdentifier owner) target), reader 2 (OneArticle (collectionIdentifier owner) other), reader 3 (WholeCollection (collectionIdentifier owner))]

            _ <- submitDeletion host (ownerToken owner) target
            pages <- mapM (runApplication (application ignoreMessages host) . pageRequest) readers
            map exchangeStatus pages @?= [404, 200, 200]
        , testCase "method override and redirect fields are ignored" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)

            response <- submitForm "delete" ignoreMessages host (ownerToken owner) [("article", renderArticleId target), ("_method", "GET"), ("goto", "https://evil.example/")]
            (exchangeStatus response, lookup "Location" (exchangeHeaders response)) @?= (303, Just ("/b/" <> encodeUtf8 (ownerToken owner)))
            ownerPage host owner >>= (`assertContains` "No articles yet.")
        , testCase "a deletion reaches only the collection of its bearer" . withCollections $ \_ host -> do
            first' <- newCollection host
            second' <- newCollection host
            shared <- addArticle first' articleA "First collection" "https://example.com/a" (day 1)
            _ <- addArticle second' articleA "Second collection" "https://example.com/a" (day 1)
            foreign' <- addArticle second' articleB "Foreign" "https://example.com/b" (day 2)

            withUnchangedPage host second' $ do
                missing <- withUnchangedPage host first' (submitDeletion host (ownerToken first') foreign')
                deleted <- submitDeletion host (ownerToken first') shared
                assertSameResponse deleted missing
            ownerPage host first' >>= (`assertContains` "No articles yet.")
        , testCase "a grant that may not delete the article gets the invalid-link page, also beside a writer or a corrupt article" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleB "Target" "https://example.com/b" (day 1)
            other <- addArticle owner "123e4567-e89b-42d3-a456-426614174004" "Other" "https://example.com/c" (day 1)
            let whole = WholeCollection (collectionIdentifier owner)
                everything = Set.fromList [minBound .. maxBound]
            keeper <- addGrant owner 1 (Set.delete DeleteArticles everything) whole later
            outside <- addGrant owner 2 everything (OneArticle (collectionIdentifier owner) other) later
            expired <- addGrant owner 3 everything whole (day 1)
            revoked <- addGrant owner 4 everything whole later
            removeGrant owner revoked
            unknown <- unknownBearer owner

            page <- runApplication (application ignoreMessages host) (pageRequest keeper)
            assertMissing (exchangeBody page) (encodeUtf8 (keeper <> "/delete"))
            let allDenied = forM_ ((,) <$> [keeper, outside, expired, revoked, unknown] <*> [target, missingArticle]) $ uncurry (assertDeletionDenied host)
            withUnchangedPage host owner $ allDenied >> holdWriteLock owner allDenied
            corruptArticle owner articleA (day 2)
            allDenied
        , testCase "a malformed article gives 400" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner articleA "Target" "https://example.com/a" (day 1)

            withUnchangedPage host owner . forM_ [[], [("article", "")], [("article", "not-an-article")]] $ \fields -> do
                response <- submitForm "delete" ignoreMessages host (ownerToken owner) fields
                exchangeStatus response @?= 400
        , testCase "faults give 503 or 500 and never name the bearer" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            (logMessage, logged) <- capturingMessages
            let submitLogging = submitForm "delete" logMessage host (ownerToken owner) [("article", renderArticleId target)]

            withUnchangedPage host owner . forM_ [holdExclusive, holdWriteLock] $ \hold -> do
                busy <- hold owner submitLogging
                (exchangeStatus busy, lookup "Retry-After" (exchangeHeaders busy)) @?= (503, Just "1")
            logged >>= (@?= [])

            damage owner "DELETE FROM collection_meta"
            corrupt <- submitLogging
            exchangeStatus corrupt @?= 500
            logged >>= (@?= ["Collection " <> renderCollectionId (collectionIdentifier owner) <> " has corrupt data."])
        , testCase "a deletion that can’t be written fails, but one of a missing article has nothing to write" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            damage owner "CREATE TRIGGER reject_deletion BEFORE DELETE ON article BEGIN SELECT RAISE(ABORT, 'rejected'); END"

            withUnchangedPage host owner $ do
                responses <- mapM (submitDeletion host (ownerToken owner)) [target, missingArticle]
                map exchangeStatus responses @?= [500, 303]
        , testCase "a grant that expires during its deletion gets the invalid-link page" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            holder <- addGrant owner 1 (Set.singleton DeleteArticles) (OneArticle (collectionIdentifier owner) target) (day 3)

            -- The description samples the clock first and the deletion second.
            clock <- clockWithSamples 1 (day 2) (day 3)
            withUnchangedPage host owner $ assertDeletionDenied host{hostClock = clock} holder target
        ]

articleA, articleB :: Text
articleA = "123e4567-e89b-42d3-a456-426614174002"
articleB = "123e4567-e89b-42d3-a456-426614174003"

-- | The fields of the form for the title or the tags, for an article, an expected revision, and a new value.
edit, editTags :: ArticleId -> Text -> Text -> [(ByteString, Text)]
edit article expected title = [("edition", renderArticleId article <> "." <> expected), ("title", title)]
editTags article expected tags = [("edition", renderArticleId article <> "." <> expected), ("tags", tags)]

editBoth :: ArticleId -> Text -> Text -> Text -> [(ByteString, Text)]
editBoth article expected title tags = edit article expected title <> [("tags", tags)]

-- | The fields of the read-state form for an article, an expected revision, and a new state.
mark :: ArticleId -> Text -> Text -> [(ByteString, Text)]
mark article expected state = [(encodeUtf8 state, renderArticleId article <> "." <> expected)]

missingArticle :: ArticleId
missingArticle = either (error . show) id (parseArticleId "123e4567-e89b-42d3-a456-426614174009")

submitEdit, submitState :: CollectionHost -> Text -> [(ByteString, Text)] -> IO Exchange
submitEdit = submitForm "edit" ignoreMessages
submitState = submitForm "state" ignoreMessages

submitDeletion :: CollectionHost -> Text -> ArticleId -> IO Exchange
submitDeletion host token article = submitForm "delete" ignoreMessages host token [("article", renderArticleId article)]

submitForm :: Text -> (Text -> IO ()) -> CollectionHost -> Text -> [(ByteString, Text)] -> IO Exchange
submitForm = submitWith []

-- | Submit a form whose action has this query, to a verb that the server knows, because any other would get the page of a denial too.
submitWith :: Query -> Text -> (Text -> IO ()) -> CollectionHost -> Text -> [(ByteString, Text)] -> IO Exchange
submitWith query verb logMessage host token fields = do
    assertBool ("no form has the verb " <> Text.unpack verb) (isJust (route "POST" ["b", token, verb]))
    form <- formRequest token verb (renderSimpleQuery False (map (fmap encodeUtf8) fields))
    runApplication (application logMessage host) form{queryString = query}

-- | Queries of a view with other names and values, some of which would lead elsewhere if a redirect contained them.
generatedQuery :: Gen Query
generatedQuery = listOf ((,) <$> oneof [QuickCheck.elements ["all", "tag", "search", "page"], hostile] <*> oneof [pure Nothing, Just <$> hostile, Just . Char8.pack . show <$> choose (0, 200 :: Int)])
  where
    hostile = oneof [QuickCheck.elements ["", "goto", "added", "https://evil.example/", "2&goto=//evil.example", "2#fragment", "2\r\nSet-Cookie: a=b", "\xff"], encodeUtf8 . Text.pack <$> arbitrary]

-- | Each edit receives the same response as a malformed link.
assertDenied :: EditForm -> CollectionHost -> Text -> [[(ByteString, Text)]] -> Assertion
assertDenied form host token edits = do
    reference <- runApplication (application ignoreMessages host) (pageRequest "v2.malformed")
    forM_ edits $ submitForm (formVerb form) ignoreMessages host token >=> assertSameResponse reference

-- | The deletion receives the same response as a malformed link.
assertDeletionDenied :: CollectionHost -> Text -> ArticleId -> Assertion
assertDeletionDenied host token article = do
    reference <- runApplication (application ignoreMessages host) (pageRequest "v2.malformed")
    submitDeletion host token article >>= assertSameResponse reference

-- | The page has a form for the title of the article, with the revision and the escaped title.
assertForm :: ByteString -> ArticleId -> ByteString -> ByteString -> Assertion
assertForm html article expected title = do
    assertContains (formOf "edit" html article) "method=\"post\""
    assertContains (formOf "edit" html article) ("name=\"edition\" " <> editionOf article expected)
    assertContains (formOf "edit" html article) ("value=\"" <> title <> "\"")

-- | The owner’s page has a read-state form for the article with the revision, the state it submits, and the text of its button.
assertState :: CollectionHost -> Collection -> ArticleId -> ByteString -> ByteString -> ByteString -> Assertion
assertState host owner article expected state label = do
    form <- flip (formOf "state") article <$> ownerPage host owner
    mapM_ (assertContains form) ["method=\"post\"", "name=\"" <> state <> "\" " <> editionOf article expected, ">" <> label <> "<"]

-- | The form of the article with the class of this verb, or nothing if the page has none.
formOf :: ByteString -> ByteString -> ArticleId -> ByteString
formOf verb html article = encodeUtf8 . Text.concat . take 1 . filter matches . map (fst . Text.breakOn "</form>") . drop 1 $ Text.splitOn "<form" (decodeUtf8 html)
  where
    matches form = all (`Text.isInfixOf` form) ["class=\"" <> decodeUtf8 verb <> "\"", "value=\"" <> renderArticleId article]

-- | The tags that the page shows at its articles.
shownTags :: ByteString -> [Text]
shownTags = map content . elements ["bdi"] . parsePage

-- | The value of a button that sends an article with this revision.
editionOf :: ArticleId -> ByteString -> ByteString
editionOf article expected = "value=\"" <> encodeUtf8 (renderArticleId article) <> "." <> expected <> "\""

assertOrder :: ByteString -> ByteString -> ByteString -> Assertion
assertOrder html first' second' =
    assertBool "articles are not newest first" $
        ByteString.length (fst (ByteString.breakSubstring first' html)) < ByteString.length (fst (ByteString.breakSubstring second' html))

-- | The page shows one message about a problem, at the article, and it starts with this text.
assertMessage :: ByteString -> ArticleId -> Text -> Assertion
assertMessage html article message = assertMessages html article [message]

assertMessages :: ByteString -> ArticleId -> [Text] -> Assertion
assertMessages html article messages =
    zipWith (fmap . Text.take . Text.length) (messages <> repeat "") problems @?= map (Just (anchorOf article),) messages
  where
    problems = [(attribute "id" item, content problem) | (problem, around) <- elementsIn ["p", "div"] (parsePage html), attribute "class" problem == Just "error", item <- take 1 (filter ((/= Nothing) . attribute "id") around)]
