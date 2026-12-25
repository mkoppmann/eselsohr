{- |
Module      : BearerPageTests
Description : Tests of the bearer page and its title forms through the whole application

Each test creates real collections in a temporary directory, adds grants and articles through SQLite, and requests pages from the application in process, so the bearer is parsed, bound, and checked by the protected operations as in production.
One test serves the owner page over a real listener to check its headers and HEAD.
'bearerPageTests' cover the owner, a single-article reader, an add-only contributor, a delete-only holder, two collections that share an article identifier, invalid locators, escaping, and the responses to a busy or corrupt collection.

'titleFormTests' submit title edits and check the redirect, the page of a rejected edit, and the stored title and revision, which the owner’s page shows.
Every grant that may not edit the article must receive the invalid-link page for each decodable edit.
-}
module BearerPageTests
    ( bearerPageTests
    , titleFormTests
    ) where

import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime (..), fromGregorian)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Config (Listener (..))
import Eselsohr.Id (ArticleId, parseArticleId, renderArticleId, renderCollectionId)
import Eselsohr.Store.Runtime (CollectionHost)
import Eselsohr.Web.Server (application, securityHeaders, serverSettings)
import Network.HTTP.Types (renderSimpleQuery)
import Network.Wai.Handler.Warp (testWithApplicationSettings)
import RawHttp (RawResponse (..), exchange, header, request)
import System.Directory (listDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))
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
        , testCase "an add-only contributor sees the add form and no article" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner articleA "Hidden article" "https://example.com/hidden" (day 1)
            contributor <- addGrant owner 2 (Set.singleton AddArticles) (WholeCollection (collectionIdentifier owner)) later

            page <- runApplication (application ignoreMessages host) (pageRequest contributor)
            exchangeStatus page @?= 200
            assertContains (exchangeBody page) ("action=\"/b/" <> encodeUtf8 contributor <> "/add\"")
            assertMissing (exchangeBody page) "Hidden article"
            assertMissing (exchangeBody page) "example.com"
        , testCase "a delete-only holder of one article sees no contents" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target article" "https://example.com/target" (day 1)
            holder <- addGrant owner 3 (Set.singleton DeleteArticles) (OneArticle (collectionIdentifier owner) target) later

            page <- runApplication (application ignoreMessages host) (pageRequest holder)
            exchangeStatus page @?= 200
            assertMissing (exchangeBody page) "Target article"
            assertMissing (exchangeBody page) "example.com"
            assertContains (exchangeBody page) "This link offers no actions on this page."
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

titleFormTests :: TestTree
titleFormTests =
    testGroup
        "Title form"
        [ testCase "the owner changes a title with the listed form" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Old title" "https://example.com/a" (day 1)
            before <- ownerPage host owner
            assertContains before ("action=\"/b/" <> encodeUtf8 (ownerToken owner) <> "/title\"")
            assertForm before target "0" "Old title"

            response <- submitTitle host (ownerToken owner) (edit target "0" "  New   title ")
            exchangeStatus response @?= 303
            lookup "Location" (exchangeHeaders response) @?= Just ("/b/" <> encodeUtf8 (ownerToken owner))

            after <- ownerPage host owner
            assertForm after target "1" "New title"
            assertMissing after "Old title"
        , testCase "a matching no-op succeeds and keeps the revision" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Same title" "https://example.com/a" (day 1)

            response <- submitTitle host (ownerToken owner) (edit target "0" "Same title")
            exchangeStatus response @?= 303
            page <- ownerPage host owner
            assertForm page target "0" "Same title"
        , testCase "a stale edit gives 409 with the submitted title, which then replaces the shown one" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "First" "https://example.com/a" (day 1)
            _ <- addArticle owner articleB "Other" "https://example.com/b" (day 2)
            _ <- submitTitle host (ownerToken owner) (edit target "0" "Second")

            stale <- submitTitle host (ownerToken owner) (edit target "0" "<b>Third</b>")
            exchangeStatus stale @?= 409
            assertMessage (exchangeBody stale) target "This article changed after you opened the page"
            assertContains (exchangeBody stale) ">Second</a>"
            assertForm (exchangeBody stale) target "1" "&lt;b&gt;Third&lt;/b&gt;"
            assertMissing (exchangeBody stale) "<b>"
            unchanged <- ownerPage host owner
            assertForm unchanged target "1" "Second"

            again <- submitTitle host (ownerToken owner) (edit target "1" "Third")
            exchangeStatus again @?= 303
            replaced <- ownerPage host owner
            assertForm replaced target "2" "Third"
        , testCase "a stale no-op is a conflict" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "First" "https://example.com/a" (day 1)
            _ <- submitTitle host (ownerToken owner) (edit target "0" "Second")

            stale <- submitTitle host (ownerToken owner) (edit target "0" "Second")
            exchangeStatus stale @?= 409
            page <- ownerPage host owner
            assertForm page target "1" "Second"
        , testCase "an invalid title gives 422 and keeps the submitted title and revision" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "First" "https://example.com/a" (day 1)
            other <- addArticle owner articleB "Other" "https://example.com/b" (day 2)
            _ <- submitTitle host (ownerToken owner) (edit target "0" "Second")

            let tooLong = "\"><script>" <> Text.replicate 500 "a"
            rejected <- submitTitle host (ownerToken owner) (edit target "0" tooLong)
            exchangeStatus rejected @?= 422
            assertMessage (exchangeBody rejected) target "The title must contain text"
            assertForm (exchangeBody rejected) target "0" ("&quot;&gt;&lt;script&gt;" <> ByteString.replicate 500 0x61)
            assertForm (exchangeBody rejected) other "0" "Other"
            assertMissing (exchangeBody rejected) "<script"

            empty <- submitTitle host (ownerToken owner) [("article", renderArticleId target), ("revision", "1")]
            exchangeStatus empty @?= 422
            assertMessage (exchangeBody empty) target "The title must contain text"
            assertMissing (formOf (exchangeBody empty) target) "Second"
            page <- ownerPage host owner
            assertForm page target "1" "Second"
        , testCase "method override and redirect fields are ignored" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "First" "https://example.com/a" (day 1)

            response <- submitTitle host (ownerToken owner) (edit target "0" "Second" <> [("_method", "DELETE"), ("goto", "https://evil.example/")])
            exchangeStatus response @?= 303
            lookup "Location" (exchangeHeaders response) @?= Just ("/b/" <> encodeUtf8 (ownerToken owner))
            page <- ownerPage host owner
            assertForm page target "1" "Second"
        , testCase "a grant without Read or ChangeTitles gets the invalid-link page for every edit" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            let whole = WholeCollection (collectionIdentifier owner)
                everything = Set.fromList [minBound .. maxBound]
            blind <- addGrant owner 1 (Set.delete ReadArticles everything) whole later
            reader <- addGrant owner 2 (Set.delete ChangeTitles everything) whole later

            forM_ [blind, reader] $ \token -> do
                page <- runApplication (application ignoreMessages host) (pageRequest token)
                assertMissing (exchangeBody page) "/title\""
                assertDenied host token (editsOf target)
                assertDenied host token [edit missingArticle "0" "New"]
            page <- ownerPage host owner
            assertForm page target "0" "Target"
        , testCase "a one-article holder edits its article and no other" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            other <- addArticle owner articleB "Other" "https://example.com/b" (day 2)
            holder <- addGrant owner 1 (Set.fromList [ReadArticles, ChangeTitles]) (OneArticle (collectionIdentifier owner) target) later

            assertDenied host holder (editsOf other)
            assertDenied host holder [edit missingArticle "0" "New", edit missingArticle "0" ""]
            stale <- submitTitle host holder (edit target "7" "New")
            exchangeStatus stale @?= 409
            assertMissing (exchangeBody stale) "Other"
            response <- submitTitle host holder (edit target "0" "New")
            exchangeStatus response @?= 303

            page <- ownerPage host owner
            assertForm page target "1" "New"
            assertForm page other "0" "Other"
        , testCase "an edit reaches only the collection of its bearer" . withCollections $ \_ host -> do
            first' <- newCollection host
            second' <- newCollection host
            shared <- addArticle first' articleA "First collection" "https://example.com/a" (day 1)
            _ <- addArticle second' articleA "Second collection" "https://example.com/a" (day 1)
            foreign' <- addArticle second' articleB "Foreign" "https://example.com/b" (day 2)

            response <- submitTitle host (ownerToken first') (edit shared "0" "Changed")
            exchangeStatus response @?= 303
            missing <- submitTitle host (ownerToken first') (edit foreign' "0" "Changed")
            exchangeStatus missing @?= 409
            assertContains (exchangeBody missing) "The article you edited no longer exists."
            assertMissing (exchangeBody missing) "Foreign"

            page <- ownerPage host second'
            assertForm page shared "0" "Second collection"
            assertForm page foreign' "0" "Foreign"
        , testCase "malformed articles and revisions give 400" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            reader <- addGrant owner 1 (Set.singleton ReadArticles) (WholeCollection (collectionIdentifier owner)) later

            forM_ ["", "-1", "1.0", "x", "9223372036854775808", "99999999999999999999"] $ \number -> do
                response <- submitTitle host (ownerToken owner) (edit target number "New")
                (number, exchangeStatus response) @?= (number, 400)
            malformed <- submitTitle host (ownerToken owner) [("article", "not-an-article"), ("revision", "0"), ("title", "New")]
            exchangeStatus malformed @?= 400
            assertDenied host reader [edit target "9223372036854775808" "New"]

            page <- ownerPage host owner
            assertForm page target "0" "Target"
        , testCase "an invalid title gives 422 whatever its article and revision" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)

            missing <- submitTitle host (ownerToken owner) (edit missingArticle "0" "")
            exchangeStatus missing @?= 422
            assertContains (exchangeBody missing) "The article you edited no longer exists."
            outOfRange <- submitTitle host (ownerToken owner) (edit target "9223372036854775808" "")
            exchangeStatus outOfRange @?= 422
        , testCase "unknown, expired, and revoked bearers get the invalid-link page" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            let editor = Set.fromList [ReadArticles, ChangeTitles]
            expired <- addGrant owner 1 editor (WholeCollection (collectionIdentifier owner)) (day 1)
            revoked <- addGrant owner 2 editor (WholeCollection (collectionIdentifier owner)) later
            removeGrant owner revoked
            unknown <- unknownBearer owner

            forM_ [unknown, expired, revoked] $ \token -> assertDenied host token (editsOf target)
            page <- ownerPage host owner
            assertForm page target "0" "Target"
        , testCase "faults give 503 or 500 and never name the bearer" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleA "Target" "https://example.com/a" (day 1)
            exhausted <- addArticle owner articleB "Exhausted" "https://example.com/b" (day 2)
            exhaustRevision owner exhausted
            broken <- newCollection host
            corruptArticle broken articleA (day 1)
            (logMessage, logged) <- capturingMessages
            let submit = submitTitleLogging logMessage host . ownerToken

            busy <- holdExclusive owner (submit owner (edit target "0" "New"))
            (exchangeStatus busy, lookup "Retry-After" (exchangeHeaders busy)) @?= (503, Just "1")
            writing <- holdWriteLock owner (submit owner (edit target "0" "New"))
            exchangeStatus writing @?= 503
            logged >>= (@?= [])

            corrupt <- submit broken (edit target "0" "New")
            exchangeStatus corrupt @?= 500
            corruptPage <- submit broken (edit target "0" "")
            exchangeStatus corruptPage @?= 500
            atLimit <- submit owner (edit exhausted "9223372036854775807" "New")
            exchangeStatus atLimit @?= 500
            let message collection problem = "Collection " <> renderCollectionId (collectionIdentifier collection) <> " " <> problem <> "."
            logged >>= (@?= [message broken "has corrupt data", message broken "has corrupt data", message owner "is unavailable"])
        , testCase "a denied edit gets the same response beside a writer or a corrupt article" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner articleB "Target" "https://example.com/b" (day 1)
            reader <- addGrant owner 1 (Set.singleton ReadArticles) (WholeCollection (collectionIdentifier owner)) later
            revoked <- addGrant owner 2 (Set.fromList [ReadArticles, ChangeTitles]) (WholeCollection (collectionIdentifier owner)) later
            removeGrant owner revoked

            holdWriteLock owner . forM_ [reader, revoked] $ \token -> assertDenied host token (editsOf target)
            corruptArticle owner articleA (day 2)
            forM_ [reader, revoked] $ \token -> assertDenied host token (editsOf target)
        ]
  where
    -- A valid, a stale, and an invalid edit of an article at revision zero.
    editsOf article = [edit article "0" "New", edit article "1" "New", edit article "0" ""]
    missingArticle = either (error . show) id (parseArticleId "123e4567-e89b-42d3-a456-426614174009")

articleA, articleB :: Text
articleA = "123e4567-e89b-42d3-a456-426614174002"
articleB = "123e4567-e89b-42d3-a456-426614174003"

-- | The fields of the title form for an article, an expected revision, and a new title.
edit :: ArticleId -> Text -> Text -> [(ByteString, Text)]
edit article expected title = [("article", renderArticleId article), ("revision", expected), ("title", title)]

submitTitle :: CollectionHost -> Text -> [(ByteString, Text)] -> IO Exchange
submitTitle = submitTitleLogging ignoreMessages

submitTitleLogging :: (Text -> IO ()) -> CollectionHost -> Text -> [(ByteString, Text)] -> IO Exchange
submitTitleLogging logMessage host token fields = do
    form <- formRequest token "title" (renderSimpleQuery False (map (fmap encodeUtf8) fields))
    runApplication (application logMessage host) form

ownerPage :: CollectionHost -> Collection -> IO ByteString
ownerPage host owner = exchangeBody <$> runApplication (application ignoreMessages host) (pageRequest (ownerToken owner))

-- | Each edit receives the same response as a malformed link.
assertDenied :: CollectionHost -> Text -> [[(ByteString, Text)]] -> Assertion
assertDenied host token edits = do
    reference <- runApplication (application ignoreMessages host) (pageRequest "v2.malformed")
    forM_ edits $ \fields -> do
        response <- submitTitle host token fields
        (exchangeStatus response, exchangeHeaders response, exchangeBody response)
            @?= (exchangeStatus reference, exchangeHeaders reference, exchangeBody reference)

-- | The page has a title form for the article with the revision and the escaped title.
assertForm :: ByteString -> ArticleId -> ByteString -> ByteString -> Assertion
assertForm html article expected title = do
    assertContains (formOf html article) ("name=\"revision\" value=\"" <> expected <> "\"")
    assertContains (formOf html article) ("value=\"" <> title <> "\"")

-- | The title form of an article, from its article field on.
formOf :: ByteString -> ArticleId -> ByteString
formOf html article = fst . ByteString.breakSubstring "</form>" . snd $ ByteString.breakSubstring (articleField article) html

articleField :: ArticleId -> ByteString
articleField article = "name=\"article\" value=\"" <> encodeUtf8 (renderArticleId article) <> "\""

day :: Integer -> UTCTime
day n = UTCTime (fromGregorian 2026 1 1) 0 `addDays'` n
  where
    addDays' (UTCTime date time) days = UTCTime (toEnum (fromEnum date + fromInteger days)) time

-- | A deadline far in the future of the host clock that binds the bearer.
later :: UTCTime
later = UTCTime (fromGregorian 2100 1 1) 0

assertContains :: ByteString -> ByteString -> Assertion
assertContains html needle = assertBool ("missing " <> Char8.unpack needle) (needle `ByteString.isInfixOf` html)

assertMissing :: ByteString -> ByteString -> Assertion
assertMissing html needle = assertBool ("unexpected " <> Char8.unpack needle) . not $ needle `ByteString.isInfixOf` html

assertOrder :: ByteString -> ByteString -> ByteString -> Assertion
assertOrder html first' second' =
    assertBool "articles are not newest first" $
        ByteString.length (fst (ByteString.breakSubstring first' html)) < ByteString.length (fst (ByteString.breakSubstring second' html))

-- | The page shows the message once, directly before the title form of the article.
assertMessage :: ByteString -> ArticleId -> ByteString -> Assertion
assertMessage html article message = do
    let (_, found) = ByteString.breakSubstring message html
        (between, _) = ByteString.breakSubstring (articleField article) found
    assertContains html message
    assertMissing (ByteString.drop 1 found) message
    assertMissing between "name=\"article\""
