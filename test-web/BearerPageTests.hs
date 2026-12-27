{- |
Module      : BearerPageTests
Description : Tests of the page that a link leads to, through the whole application

"PageTests" has the details of the page, and these tests show which holder sees what, and who sees nothing.
-}
module BearerPageTests (bearerPageTests) where

import ArticleForms
import Control.Monad (forM, forM_, zipWithM_, (>=>))
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Eselsohr.Article (Article (..))
import Eselsohr.Capability (Permission (..))
import Eselsohr.Web.Server (securityHeaders, serverSettings)
import Eselsohr.WebUrl (parseWebUrl)
import Holders
import Markup (contents, elements)
import Network.Wai.Handler.Warp (defaultSettings, testWithApplicationSettings)
import RawHttp (RawResponse (..), exchange, header, request)
import System.Directory (listDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import WebFixtures
import Prelude hiding (until)

bearerPageTests :: TestTree
bearerPageTests = testGroup "Bearer page" [holderTests, deniedTests]

holderTests :: TestTree
holderTests =
    testGroup
        "Holders"
        [ testCase "the owner sees every article, the newest first, and the add form" . withOwner $ \owner -> do
            store owner [article 1 "Older", article 2 "Newer"]
            page <- open owner
            assertStatus 200 page
            articleTitles page @?= ["Newer", "Older"]
            page `contains` ["action=\"/b/" <> bearerOf owner <> "/add\""]
        , testCase "a real listener serves the owner page with every header, and HEAD without a body" . withOwner $ \owner -> do
            store owner [article 1 "Listed article"]
            testWithApplicationSettings (serverSettings ignoreMessages defaultSettings) (pure (serverOf owner (hostOf owner))) $ \port -> do
                let send method = exchange (fromIntegral port) (request method ("/b/" <> encodeUtf8 (bearerOf owner)) [] "")
                page <- send "GET"
                rawStatus page @?= 200
                assertContains (rawBody page) "Listed article"
                forM_ securityHeaders $ \(name, value) -> header name page @?= [value]
                header "Set-Cookie" page @?= []

                onlyHeaders <- send "HEAD"
                (rawStatus onlyHeaders, rawBody onlyHeaders) @?= (200, "")
                header "Content-Length" onlyHeaders @?= header "Content-Length" page
        , testCase "a reader of one article sees only this one" . withOwner $ \owner -> do
            let shared = article 1 "Shared"
            store owner [shared, article 2 "Private"]
            page <- addLink owner (permitting [ReadArticles]){onlyFor = Just shared} >>= open
            assertStatus 200 page
            articleTitles page @?= ["Shared"]
            page `lacks` ["Private", "<form"]
        , testCase "a contributor sees the add form and nothing about articles" . withOwner $ \owner -> do
            contributor <- addLink owner (permitting [AddArticles])
            empty <- open contributor
            assertStatus 200 empty
            empty `contains` ["action=\"/b/" <> bearerOf contributor <> "/add\""]
            store owner [article 1 "Hidden"]
            open contributor >>= assertSameResponse empty
        , testCase "a holder of one article who can’t read it sees neither its contents, nor its state, nor its tags" . withOwner $ \owner -> do
            let hidden = article 1 "Hidden"
            store owner [hidden]
            holders <- mapM (\chosen -> addLink owner (permitting chosen){onlyFor = Just hidden}) [[DeleteArticles], allBut [ReadArticles]]
            pages <- mapM open holders
            forM_ pages $ \page -> do
                assertStatus 200 page
                page `lacks` ["Hidden", "example.com"]
                length (formOf "delete" page hidden) @?= 1

            submit owner "state" (mark hidden "0" "read") >>= assertStatus 303
            submit owner "edit" (editBoth hidden "1" "Another title" "tag") >>= assertStatus 303
            mapM open holders >>= zipWithM_ assertSameResponse pages
        , testCase "whoever may read an article sees its tags as text" . withOwner $ \owner -> do
            let first = tagged "<script>, \x2069\x202e trains" (article 1 "First")
            store owner [first, tagged "economics, long reads" (article 2 "Second"), article 3 "Third"]
            reader <- addLink owner (permitting [ReadArticles])
            guest <- addLink owner (permitting [ReadArticles]){onlyFor = Just first}
            let hostile = ["<script>", "\x2069\x202e trains"]
            forM_ [(owner, [[], ["economics", "long reads"], hostile]), (reader, [[], ["economics", "long reads"], hostile]), (guest, [hostile])] $ \(holder, tags) -> do
                page <- open holder
                map (contents ["bdi"] . pure) (elements ["li"] (pageOf page)) @?= tags
                page `lacks` ["<script"]
        , testCase "two collections with the same article identifier show their own articles" . withOwner $ \owner -> do
            neighbor <- anotherOwner owner
            store owner [article 1 "First collection"]
            store neighbor [article 1 "Second collection"]
            open owner >>= (@?= ["First collection"]) . articleTitles
            open neighbor >>= (@?= ["Second collection"]) . articleTitles
        , testCase "a query parameter other than the notice changes nothing" . withOwner $ \owner -> do
            store owner [article 1 "Listed article"]
            plain <- open owner
            openAt owner "?utm_source=added&_method=DELETE" >>= assertSameResponse plain
        , testCase "titles and URLs are escaped" . withOwner $ \owner -> do
            store owner [(article 1 "<script>alert(\"x\")</script> & 'quotes'"){articleUrl = valid (parseWebUrl "https://example.com/?a=1&b=2")}]
            page <- open owner
            page `contains` ["&lt;script&gt;", "href=\"https://example.com/?a=1&amp;b=2\""]
            page `lacks` ["<script", "a=1&b=2"]
        ]

deniedTests :: TestTree
deniedTests =
    testGroup
        "Denied and failed requests"
        [ testCase "an oversized, unknown, expired, or revoked link is denied like a malformed one, and creates no file" . withCollections $ \directory host -> do
            owner <- newOwner host
            expired <- addLink owner (permitting [ReadArticles]){until = day 1}
            revoked <- addLink owner (permitting [ReadArticles])
            removeLink revoked
            unknown <- stranger owner
            let elsewhere = owner{bearerOf = "v2.Ej5FZ-ibQtOkVkJmFBdAAA.AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8"}
            files <- listDirectory directory
            forM_ [owner{bearerOf = Text.replicate 1000 "A"}, elsewhere, unknown, expired, revoked] $ open >=> assertDenied
            listDirectory directory >>= (@?= files)
        , testCase "a busy collection answers a valid and an unknown secret alike, without a message for the operator" . withOwner $ \unaware -> do
            (owner, logged) <- logging unaware
            unknown <- stranger owner
            [known, guessed] <- forM [owner, unknown] (holdExclusive (collectionOf owner) . open)
            assertBusy known
            assertSameResponse known guessed
            logged >>= (@?= [])
        , testCase "a corrupt collection causes a message for the operator that only names the collection" . withOwner $ \unaware -> do
            (owner, logged) <- logging unaware
            corruptArticle (collectionOf owner) (identifierOf (numberedArticle 1)) (day 1)
            open owner >>= assertStatus 500
            logged >>= (@?= [messageAbout owner "has corrupt data"])
        ]
