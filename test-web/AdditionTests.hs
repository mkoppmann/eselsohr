{- |
Module      : AdditionTests
Description : Tests of the add form through the whole application

The tests run in process with real collections, except for a form that is cut off on a real connection.
For a holder without ReadArticles, the receipts for new and stored URLs must be identical, and its page must show no stored article, count, or other bearer URL.
In 'titleTests', an action of the test takes the place of the website, and an addition without a title must have the same response as one with a title, whether the page has one or not.
-}
module AdditionTests (additionTests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM, forM_, zipWithM_, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Eselsohr.Article (Title, mkTitle)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Web.Server (serverSettings)
import Eselsohr.WebUrl (WebUrl, renderWebUrl)
import Markup (attribute, elements, parsePage)
import Network.HTTP.Types (renderSimpleQuery)
import Network.Wai (Application, Request (..), RequestBodyLength (..))
import Network.Wai.Handler.Warp (defaultSettings, testWithApplicationSettings)
import RawHttp (RawResponse (..), exchange, exchangeBytes, request)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))
import WebFixtures

additionTests :: TestTree
additionTests = testGroup "Add form" [formTests, titleTests]

formTests :: TestTree
formTests =
    testGroup
        "Entered titles"
        [ testCase "the owner adds an article and sees it with the notice" . withCollections $ \_ host -> do
            owner <- newCollection host
            response <- submit host (ownerToken owner) [("url", "https://example.com/new"), ("title", "A new article")]
            exchangeStatus response @?= 303
            lookup "Location" (exchangeHeaders response) @?= Just ("/b/" <> encodeUtf8 (ownerToken owner) <> "?added")

            page <- answerOf host (pageRequest (ownerToken owner)){queryString = [("added", Nothing)]}
            assertContains (exchangeBody page) "Your article was added.</p>"
            assertContains (exchangeBody page) "A new article"
            plain <- ownerPage host owner
            assertMissing plain "Your article was added"
        , testCase "a reader learns that the collection already contains the URL and keeps the submitted values" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Stored article" "https://example.com/stored" (day 1)
            reader <- addGrant owner 2 (Set.fromList [ReadArticles, AddArticles]) (WholeCollection (collectionIdentifier owner)) later

            withUnchangedPage host owner . forM_ [ownerToken owner, reader] $ \holder -> do
                rejected <- submit host holder [("url", " HTTPS://EXAMPLE.com:443/stored"), ("title", "\"><script>alert(1)</script>")]
                (exchangeStatus rejected, lookup "Location" (exchangeHeaders rejected)) @?= (409, Nothing)
                assertContains (exchangeBody rejected) "This collection already contains an article with this URL"
                assertContains (exchangeBody rejected) "value=\" HTTPS://EXAMPLE.com:443/stored\""
                assertContains (exchangeBody rejected) "value=\"&quot;&gt;&lt;script&gt;alert(1)&lt;/script&gt;\""
                assertContains (exchangeBody rejected) ">Stored article</a>"
                mapM_ (assertMissing (exchangeBody rejected)) ["<script", "Your article was added", "The URL must be", "The title must"]
                assertSingleBearer (exchangeBody rejected) holder
        , testCase "receipts for new and stored URLs are identical and reveal nothing to a contributor" . withCollections $ \_ host -> forM_ [Set.singleton AddArticles, Set.delete ReadArticles (Set.fromList [minBound .. maxBound])] $ \permissions -> do
            owner <- newCollection host
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Stored article" "https://example.com/stored" (day 1)
            contributor <- addGrant owner 2 permissions (WholeCollection (collectionIdentifier owner)) later

            fresh <- submit host contributor [("url", "https://example.com/fresh"), ("title", "Fresh")]
            stored <- submit host contributor [("url", "https://example.com/stored"), ("title", "Another title")]
            exchangeStatus stored @?= 303
            assertSameResponse stored fresh

            receipt <- answerOf host (pageRequest contributor){queryString = [("added", Nothing)]}
            assertContains (exchangeBody receipt) "Your article was added, unless the collection already contained its URL."
            mapM_ (assertMissing (exchangeBody receipt)) ["Stored article", "Fresh", "example.com", encodeUtf8 (ownerToken owner)]
            assertSingleBearer (exchangeBody receipt) contributor

            remaining <- ownerPage host owner
            assertContains remaining "Stored article"
            assertMissing remaining "Another title"
            assertContains remaining "Fresh"
        , testCase "a full collection rejects new and stored URLs alike and keeps the submitted values" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Stored article" "https://example.com/stored" (day 1)
            contributor <- addGrant owner 1 (Set.singleton AddArticles) (WholeCollection (collectionIdentifier owner)) later
            blind <- addGrant owner 2 (Set.delete AddArticles (Set.fromList [minBound .. maxBound])) (WholeCollection (collectionIdentifier owner)) later
            let full = host{hostQuota = 1}
                addition url = [("url", url), ("title", "\"><script>alert(1)</script>")]

            withUnchangedPage host owner $ do
                forM_ [(ownerToken owner, assertContains), (contributor, assertMissing)] $ \(holder, assertListed) -> do
                    stored <- submit full holder (addition "https://example.com/stored")
                    (exchangeStatus stored, lookup "Location" (exchangeHeaders stored)) @?= (409, Nothing)
                    mapM_ (assertContains (exchangeBody stored)) ["This collection is full, so nothing was added.", "value=\"https://example.com/stored\"", "value=\"&quot;&gt;&lt;script&gt;alert(1)&lt;/script&gt;\""]
                    mapM_ (assertMissing (exchangeBody stored)) ["<script", "already contains", "Your article was added"]
                    assertListed (exchangeBody stored) "Stored article"
                    assertSingleBearer (exchangeBody stored) holder

                    fresh <- submit full holder (addition "https://example.com/unseen")
                    assertSameResponse stored fresh{exchangeBody = replaceUrl "unseen" "stored" (exchangeBody fresh)}
                assertDenied full blind [validAddition, invalidAddition]
        , testCase "a link for one article stores only the first of two submissions, and explains every later one instead of showing the form" . withCollections $ \_ host ->
            forM_ [Set.singleton AddArticles, Set.fromList [ReadArticles, AddArticles]] $ \permissions -> do
                owner <- newCollection host
                _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Stored article" "https://example.com/stored" (day 1)
                holder <- addGrant owner 1 permissions (WholeCollection (collectionIdentifier owner)) later
                limitGrant owner holder 1

                invalid <- submit host holder invalidAddition
                exchangeStatus invalid @?= 422
                mapM_ (assertContains (exchangeBody invalid)) ["This link can add at most 1 more article.", urlField]
                submit host holder validAddition >>= (@?= 303) . exchangeStatus
                receipt <- receiptOf host holder
                mapM_ (assertContains (exchangeBody receipt)) ["Your article was added", "add any more articles.</p>"]
                mapM_ (assertMissing (exchangeBody receipt)) [urlField, "nothing was added"]

                withUnchangedPage host owner . forM_ [(url, title) | url <- ["https://example.com/new", "https://example.com/unseen", "https://example.com/stored", "\"><i>", ""], title <- ["New", "\"><b>", ""]] $ \(url, title) -> do
                    (rejected, requests) <- submitFinding (Just "Found") host holder [("url", url), ("title", title)]
                    (exchangeStatus rejected, requests) @?= (409, [])
                    assertContains (exchangeBody rejected) "add any more articles, so nothing was added now. If you clicked twice,"
                    mapM_ (assertMissing (exchangeBody rejected)) [urlField, "<i>", "<b>", "already contains", "must be", "Your article was added"]
                    [(name, value) | input <- elements ["input"] (parsePage (exchangeBody rejected)), isJust (attribute "readonly" input), let { name = attribute "value" input }, let { value = attribute "dir" input }] @?= [(Just (decodeUtf8 text), Just "auto") | text <- [url, title], text /= ""]
        , testCase "a contributor gets the same responses for stored and new URLs until the link is used up and after that" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Stored article" "https://example.com/stored" (day 1)
            contributor <- addGrant owner 1 (Set.delete ReadArticles (Set.fromList [minBound .. maxBound])) (WholeCollection (collectionIdentifier owner)) later
            let submitAll names = do
                    limitGrant owner contributor 2
                    concat <$> forM names (\name -> map (named name) <$> sequence [submit host contributor [("url", "https://example.com/" <> encodeUtf8 name), ("title", "Title")], receiptOf host contributor])
                named name response = response{exchangeBody = replaceUrl name "stored" (exchangeBody response)}

            stored <- submitAll ["stored", "stored", "stored"]
            fresh <- submitAll ["unseen", "second", "latest"]
            map exchangeStatus stored @?= [303, 200, 303, 200, 409, 200]
            zipWithM_ assertSameResponse stored fresh
        , testCase "a submission gets the page of the used-up link if another one takes the last addition before this page is read" . withCollections $ \_ host ->
            -- The grant is checked first, and a stored URL without a title is found in the second transaction.
            forM_ [(Set.singleton AddArticles, validAddition, 1), (Set.singleton AddArticles, invalidAddition, 1), (Set.fromList [ReadArticles, AddArticles], [("url", "https://example.com/stored")], 2)] $ \(permissions, addition, transactions) -> do
                owner <- newCollection host
                _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Stored article" "https://example.com/stored" (day 1)
                holder <- addGrant owner 1 permissions (WholeCollection (collectionIdentifier owner)) later
                limitGrant owner holder 1
                (_, (rejected, _)) <- overtakenAt transactions owner host (submit host holder [("url", "https://example.com/faster"), ("title", "Faster")]) $ \overtaken -> submitFinding (Just "Found") overtaken holder addition
                exchangeStatus rejected @?= 409
                assertContains (exchangeBody rejected) "so nothing was added now."
                mapM_ (assertMissing (exchangeBody rejected)) [urlField, "already contains"]
        , testCase "invalid and empty fields give 422 with escaped values and store nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            rejected <- submit host (ownerToken owner) [("url", "\"><script>alert(1)</script>"), ("title", "")]
            exchangeStatus rejected @?= 422
            assertContains (exchangeBody rejected) "The URL must be"
            assertContains (exchangeBody rejected) "The title must"
            assertContains (exchangeBody rejected) "value=\"&quot;&gt;&lt;script&gt;alert(1)&lt;/script&gt;\""
            assertMissing (exchangeBody rejected) "<script"

            contributor <- addGrant owner 2 (Set.singleton AddArticles) (WholeCollection (collectionIdentifier owner)) later
            invisible <- submit host contributor [("url", "https://example.com/new"), ("title", encodeUtf8 "\x200b\x3164")]
            exchangeStatus invisible @?= 422
            assertContains (exchangeBody invisible) "The title must"

            page <- ownerPage host owner
            assertContains page "No articles yet."
        , testCase "method override and redirect fields are ignored" . withCollections $ \_ host -> do
            owner <- newCollection host
            response <- submit host (ownerToken owner) [("url", "https://example.com/a"), ("title", "A"), ("_method", "DELETE"), ("goto", "https://evil.example/")]
            exchangeStatus response @?= 303
            lookup "Location" (exchangeHeaders response) @?= Just ("/b/" <> encodeUtf8 (ownerToken owner) <> "?added")
        , testCase "a one-article holder's submission is denied, valid or not" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Target" "https://example.com/target" (day 1)
            holder <- addGrant owner 3 (Set.fromList [ReadArticles, AddArticles]) (OneArticle (collectionIdentifier owner) target) later
            withUnchangedPage host owner $ assertDenied host holder [validAddition, invalidAddition]
        , testCase "a denied addition gets the same response beside a writer or a corrupt article" . withCollections $ \_ host -> do
            owner <- newCollection host
            let whole = WholeCollection (collectionIdentifier owner)
            reader <- addGrant owner 1 (Set.delete AddArticles (Set.fromList [minBound .. maxBound])) whole later
            expired <- addGrant owner 2 (Set.singleton AddArticles) whole (day 1)
            revoked <- addGrant owner 3 (Set.singleton AddArticles) whole later
            removeGrant owner revoked
            unknown <- unknownBearer owner
            let denied = forM_ [reader, expired, revoked, unknown] $ \token -> assertDenied host token [validAddition, invalidAddition]

            denied
            holdWriteLock owner denied
            corruptArticle owner "123e4567-e89b-42d3-a456-426614174002" (day 1)
            denied
        , testCase "a grant that expires during its addition gets the invalid-link page" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Stored article" "https://example.com/stored" (day 1)
            holder <- addGrant owner 1 (Set.fromList [ReadArticles, AddArticles]) (WholeCollection (collectionIdentifier owner)) (day 3)

            -- Each transaction samples the clock once: the description, the addition of valid input, and after a rejection both reads of the page.
            let storedAddition = [("url", "https://example.com/stored"), ("title", "Again")]
            withUnchangedPage host owner . forM_ [(validAddition, 1), (storedAddition, 1), (storedAddition, 2), (storedAddition, 3), (invalidAddition, 1), (invalidAddition, 2)] $ \(addition, samples) -> do
                clock <- clockWithSamples samples (day 2) (day 3)
                assertDenied host{hostClock = clock} holder [addition]
        , testCase "an invalid addition gives 503 if the page with it can’t be shown" . withCollections $ \_ host -> do
            owner <- newCollection host
            busy <- holdAfterFirstTransaction owner host $ \held -> submit held (ownerToken owner) invalidAddition
            (exchangeStatus busy, lookup "Retry-After" (exchangeHeaders busy)) @?= (503, Just "1")
        , testCase "a permitted addition beside a writer gives 503 and stores nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            busy <- holdWriteLock owner (submit host (ownerToken owner) validAddition)
            (exchangeStatus busy, lookup "Retry-After" (exchangeHeaders busy)) @?= (503, Just "1")
            assertContains (exchangeBody busy) "The collection is busy. Please try again in a moment."

            page <- ownerPage host owner
            assertContains page "No articles yet."
        , testCase "an undecodable body gives 400 and an oversized one 413" . withCollections $ \_ host -> do
            owner <- newCollection host
            undecodable <- formRequest (ownerToken owner) "add" "url=%FF&title=x"
            answerOf host undecodable >>= (@?= 400) . exchangeStatus
            oversized <- formRequest (ownerToken owner) "add" (ByteString.replicate (160 * 1024 + 1) 0x61)
            answerOf host oversized >>= (@?= 413) . exchangeStatus
        , testCase "the longest input within the limits of both fields is validated" . withCollections $ \_ host -> do
            owner <- newCollection host
            let fourBytes count = encodeUtf8 (Text.replicate count "\x1F434")
            rejected <- submit host (ownerToken owner) [("url", fourBytes 8192), ("title", fourBytes 4096)]
            exchangeStatus rejected @?= 422
        , testCase "a form that is cut off on the connection stores nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            let body = "url=https%3A%2F%2Fexample.com%2Fnew&title=New"
                form size = request "POST" ("/b/" <> encodeUtf8 (ownerToken owner) <> "/add") ["Content-Length: " <> Char8.pack (show size)] body

            testWithApplicationSettings (serverSettings ignoreMessages defaultSettings) (pure (application ignoreMessages host)) $ \port -> do
                cutOff <- exchangeBytes (fromIntegral port) (form (ByteString.length body + 1))
                cutOff @?= ""
                page <- ownerPage host owner
                assertContains page "No articles yet."

                complete <- exchange (fromIntegral port) (form (ByteString.length body))
                rawStatus complete @?= 303
        , testCase "a body without a declared length or with a different one stores nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            let body = "url=https%3A%2F%2Fexample.com%2Fnew&title=New"
                size = fromIntegral (ByteString.length body)

            forM_ [(ChunkedBody, 411), (KnownLength (size + 1), 400), (KnownLength (size - 1), 400)] $ \(declared, status) -> do
                form <- formRequest (ownerToken owner) "add" body
                response <- answerOf host form{requestBodyLength = declared}
                (show declared, exchangeStatus response) @?= (show declared, status)

            page <- ownerPage host owner
            assertContains page "No articles yet."
        ]

titleTests :: TestTree
titleTests =
    testGroup
        "Titles of pages"
        [ testCase "an addition without a title gets the one of its page or its URL, with the response of an entered title" . withCollections $ \_ host -> do
            owner <- newCollection host
            contributor <- addGrant owner 1 (Set.singleton AddArticles) (WholeCollection (collectionIdentifier owner)) later
            let titles = [] : [[("title", encodeUtf8 text)] | text <- ["", " \n", "\x200b\x3164", Text.replicate 501 "\x200b"]]
            forM_ (zip [1 :: Int ..] [(holder, title, hasTitle) | holder <- [ownerToken owner, contributor], title <- titles, hasTitle <- [True, False]]) $ \(number, (holder, title, hasTitle)) -> do
                let site = "site" <> Text.show number <> ".example"
                entered <- submit host holder [("url", encodeUtf8 ("https://" <> site <> "/entered")), ("title", "Entered")]
                exchangeStatus entered @?= 303
                (response, requests) <- submitFinding (if hasTitle then Just ("Page of <" <> site <> ">") else Nothing) host holder (("url", encodeUtf8 ("https://" <> site <> "/empty")) : title)
                assertSameResponse entered response
                requests @?= ["https://" <> site <> "/empty"]
                page <- ownerPage host owner
                assertContains page (encodeUtf8 (">" <> (if hasTitle then "Page of &lt;" <> site <> "&gt;" else "https://" <> site <> "/empty") <> "</a>"))
        , testCase "an entered title and invalid input cause no request" . withCollections $ \_ host -> do
            owner <- newCollection host
            let long = Char8.replicate 501 'a'
            withUnchangedPage host owner . forM_ [([("url", ""), ("title", "")], ["The URL must be"], ["The title can have"]), ([("url", ""), ("title", long)], ["The URL must be", "The title can have"], ["must contain text"]), ([("url", "https://example.com/new"), ("title", long)], ["The title can have"], ["The URL must be"]), ([("url", "https://example.com/new"), ("title", "\0")], ["The title can have"], ["The URL must be"])] $ \(fields, messages, others) -> do
                (rejected, requests) <- submitFinding (Just "Found") host (ownerToken owner) fields
                (exchangeStatus rejected, requests) @?= (422, [])
                mapM_ (assertContains (exchangeBody rejected)) messages
                mapM_ (assertMissing (exchangeBody rejected)) others
            (response, requests) <- submitFinding (Just "Found") host (ownerToken owner) validAddition
            (exchangeStatus response, requests) @?= (303, [])
            page <- ownerPage host owner
            assertContains page ">New</a>"
        , testCase "a reader learns about a stored URL without a request, and any other holder gets the response for a new one" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Stored article" "https://example.com/stored" (day 1)
            contributor <- addGrant owner 1 (Set.delete ReadArticles (Set.fromList [minBound .. maxBound])) (WholeCollection (collectionIdentifier owner)) later
            withUnchangedPage host owner $ do
                (rejected, requests) <- submitFinding (Just "Found") host (ownerToken owner) [("url", "https://example.com/stored")]
                (exchangeStatus rejected, requests) @?= (409, [])
                mapM_ (assertContains (exchangeBody rejected)) ["This collection already contains an article with this URL", ">Stored article</a>"]
            forM_ [Just "Found", Nothing] $ \found -> do
                (stored, storedRequests) <- submitFinding found host contributor [("url", "https://example.com/stored")]
                (fresh, freshRequests) <- submitFinding found host contributor [("url", "https://example.com/fresh")]
                (storedRequests, freshRequests) @?= (["https://example.com/stored"], ["https://example.com/fresh"])
                assertSameResponse stored fresh
            remaining <- ownerPage host owner
            assertContains remaining ">Stored article</a>"
            assertContains remaining ">Found</a>"
        , testCase "a full collection rejects a URL without a title before a request" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Stored article" "https://example.com/stored" (day 1)
            contributor <- addGrant owner 1 (Set.singleton AddArticles) (WholeCollection (collectionIdentifier owner)) later
            withUnchangedPage host owner . forM_ ((,) <$> [ownerToken owner, contributor] <*> ["https://example.com/stored", "https://example.com/new"]) $ \(holder, url) -> do
                (rejected, requests) <- submitFinding (Just "Found") host{hostQuota = 1} holder [("url", url)]
                (exchangeStatus rejected, requests) @?= (409, [])
                assertContains (exchangeBody rejected) "This collection is full, so nothing was added."
        , testCase "a holder who may not add causes no request" . withCollections $ \_ host -> do
            owner <- newCollection host
            let whole = WholeCollection (collectionIdentifier owner)
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Target" "https://example.com/target" (day 1)
            single <- addGrant owner 1 (Set.fromList [minBound .. maxBound]) (OneArticle (collectionIdentifier owner) target) later
            reader <- addGrant owner 2 (Set.delete AddArticles (Set.fromList [minBound .. maxBound])) whole later
            expired <- addGrant owner 3 (Set.singleton AddArticles) whole (day 1)
            revoked <- addGrant owner 4 (Set.singleton AddArticles) whole later
            removeGrant owner revoked
            unknown <- unknownBearer owner
            reference <- answerOf host (pageRequest "v2.malformed")
            withUnchangedPage host owner . forM_ ((,) <$> [single, reader, expired, revoked, unknown, "v2.malformed"] <*> ["https://example.com/new", "https://example.com/target", ""]) $ \(holder, url) -> do
                (response, requests) <- submitFinding (Just "Found") host holder [("url", url)]
                assertSameResponse reference response
                requests @?= []
        , testCase "a link that is revoked during the request gets the invalid-link page" . withCollections $ \_ host -> forM_ [Just "Found", Nothing] $ \found -> do
            owner <- newCollection host
            reference <- answerOf host (pageRequest "v2.malformed")
            holder <- addGrant owner 1 (Set.fromList [ReadArticles, AddArticles]) (WholeCollection (collectionIdentifier owner)) later
            withUnchangedPage host owner $
                submitWith (\_ -> foundTitle found <$ removeGrant owner holder) host holder [("url", "https://example.com/new")] >>= assertSameResponse reference
        , testCase "additions that wait for their pages block neither each other nor the page of the collection" . withCollections $ \_ host -> do
            owner <- newCollection host
            arrived <- newEmptyMVar
            waiting <- forM ["a", "b", "c", "d", "e", "f", "g", "h", "i", "j"] $ \name -> do
                answered <- newEmptyMVar
                response <- newEmptyMVar
                _ <- forkIO (submitWith (\_ -> putMVar arrived () >> takeMVar answered) host (ownerToken owner) [("url", "https://" <> name <> ".example/")] >>= putMVar response)
                pure (name, answered, response)
            forM_ waiting $ \_ -> takeMVar arrived
            before <- ownerPage host owner
            assertContains before "No articles yet."
            forM_ waiting $ \(name, answered, response) -> do
                putMVar answered Nothing
                status <- exchangeStatus <$> takeMVar response
                (name, status) @?= (name, 303)
            page <- ownerPage host owner
            forM_ waiting $ \(name, _, _) -> assertContains page (">https://" <> name <> ".example/</a>")
        , testCase "every page with the add form says that the title is optional" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Stored article" "https://example.com/stored" (day 1)
            holder <- addGrant owner 1 (Set.fromList [ReadArticles, AddArticles, ChangeTitles, ChangeReadState]) (WholeCollection (collectionIdentifier owner)) later
            issuer <- addGrant owner 2 (Set.fromList [AddArticles, ReadArticles, Delegate]) (WholeCollection (collectionIdentifier owner)) later
            let form token action fields = formRequest token action (renderSimpleQuery False fields)
                edition = ("edition", "123e4567-e89b-42d3-a456-426614174002.9")
                requests =
                    [ (200, pure (pageRequest holder))
                    , (200, pure (pageRequest holder){pathInfo = ["b", holder, "link"]})
                    , (200, pure (pageRequest holder){pathInfo = ["b", holder, "links"]})
                    , (200, pure (pageRequest holder){pathInfo = ["b", holder, "delete-collection"]})
                    , (409, form holder "add" [("url", "https://example.com/stored"), ("title", "Again")])
                    , (409, form holder "edit" [edition, ("title", "Stale")])
                    , (409, form holder "state" [("read", snd edition)])
                    , (409, form issuer "link" [("permission", "read"), ("scope", "123e4567-e89b-42d3-a456-426614174009"), ("days", "7")])
                    ]
            forM_ requests $ \(status, makeRequest) -> do
                pages <- forM [applicationWithTitles (const (pure Nothing)), application ignoreMessages] $ \server -> makeRequest >>= runApplication (server host)
                map exchangeStatus pages @?= [status, status]
                map (ByteString.isInfixOf "Title (optional)" . exchangeBody) pages @?= [True, False]
        ]

submit :: CollectionHost -> Text -> [(ByteString, ByteString)] -> IO Exchange
submit host = submitTo (application ignoreMessages host)

submitTo :: Application -> Text -> [(ByteString, ByteString)] -> IO Exchange
submitTo server token fields = formRequest token "add" (renderSimpleQuery False fields) >>= runApplication server

submitWith :: (WebUrl -> IO (Maybe Title)) -> CollectionHost -> Text -> [(ByteString, ByteString)] -> IO Exchange
submitWith findTitle' host = submitTo (applicationWithTitles findTitle' host)

-- | Submit to an application that finds this title, or none, at every page, and return the response with the requested URLs.
submitFinding :: Maybe Text -> CollectionHost -> Text -> [(ByteString, ByteString)] -> IO (Exchange, [Text])
submitFinding found host token fields = do
    requests <- newIORef []
    response <- submitWith (\url -> foundTitle found <$ modifyIORef' requests (renderWebUrl url :)) host token fields
    (response,) <$> readIORef requests

foundTitle :: Maybe Text -> Maybe Title
foundTitle = fmap (valid . mkTitle)

replaceUrl :: Text -> Text -> ByteString -> ByteString
replaceUrl before after = encodeUtf8 . Text.replace ("https://example.com/" <> before) ("https://example.com/" <> after) . decodeUtf8

-- | The page to which an accepted addition redirects.
receiptOf :: CollectionHost -> Text -> IO Exchange
receiptOf host token = answerOf host (pageRequest token){queryString = [("added", Nothing)]}

-- | Part of the add form only.
urlField :: ByteString
urlField = "name=\"url\""

validAddition, invalidAddition :: [(ByteString, ByteString)]
validAddition = [("url", "https://example.com/new"), ("title", "New")]
invalidAddition = [("url", ""), ("title", "")]

assertDenied :: CollectionHost -> Text -> [[(ByteString, ByteString)]] -> Assertion
assertDenied host token additions = do
    reference <- answerOf host (pageRequest "v2.malformed")
    forM_ additions $ submit host token >=> assertSameResponse reference

-- | The page contains no bearer path other than that of the given bearer.
assertSingleBearer :: ByteString -> Text -> Assertion
assertSingleBearer html token =
    assertBool "another bearer URL appears" $
        all (ByteString.isPrefixOf (encodeUtf8 token)) (drop 1 (splitOn "/b/" html))
  where
    splitOn separator text = case ByteString.breakSubstring separator text of
        (before, rest)
            | ByteString.null rest -> [before]
            | otherwise -> before : splitOn separator (ByteString.drop (ByteString.length separator) rest)
