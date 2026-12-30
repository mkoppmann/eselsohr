{- |
Module      : AdditionTests
Description : Tests of the add form through the whole application

For a holder without ReadArticles, the receipts for new and stored URLs must be identical, and its page must show no stored article, count, or other bearer URL.
In 'titleTests', an action of the test takes the place of the website, and an addition without a title must have the same response as one with a title, whether the page has one or not.
-}
module AdditionTests (additionTests) where

import ArticleForms (edit, mark)
import Assertions (valid)
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM, forM_, zipWithM_)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Eselsohr.Article (Article (..), Title, mkTitle)
import Eselsohr.Capability (Permission (..))
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Web.Server (serverSettings)
import Eselsohr.WebUrl (renderWebUrl)
import Faults
import Holders
import Markup (attribute, elements)
import Network.Wai (RequestBodyLength (..), requestBodyLength)
import Network.Wai.Handler.Warp (defaultSettings, testWithApplicationSettings)
import RawHttp (exchange, exchangeBytes, request)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import WebFixtures
import Prelude hiding (until)

additionTests :: TestTree
additionTests = testGroup "Add form" [acceptedTests, proposedTests, rejectedTests, bodyTests, limitTests, deniedTests, titleTests]

acceptedTests :: TestTree
acceptedTests =
    testGroup
        "Accepted additions"
        [ testCase "the owner adds an article and sees it with the notice" . withOwner $ \owner -> do
            submit owner "add" [("url", "https://example.com/new"), ("title", "A new article")] >>= assertRedirect ("/b/" <> bearerOf owner <> "?added")
            openAt owner "?added" >>= (`contains` ["Your article was added.</p>", "A new article"])
            openAt owner "?all" >>= (`lacks` ["Your article was added"])
        , testCase "receipts for new and stored URLs are identical and reveal nothing to a contributor" . forM_ [[AddArticles], allBut [ReadArticles]] $ \chosen -> withOwner $ \owner -> do
            store owner [stored]
            contributor <- addLink owner (permitting chosen)

            fresh <- submit contributor "add" [("url", "https://example.com/fresh"), ("title", "Fresh")]
            repeated <- submit contributor "add" [("url", storedUrl), ("title", "Another title")]
            assertStatus 303 repeated
            assertSameResponse repeated fresh

            receipt <- openAt contributor "?added"
            receipt `contains` ["Your article was added, unless the collection already contained its URL."]
            receipt `lacks` ["Stored article", "Fresh", "example.com"]
            assertSingleBearer contributor receipt
            page <- openAt owner "?all"
            page `contains` ["Stored article", "Fresh"]
            page `lacks` ["Another title"]
        , testCase "method override and redirect fields are ignored" . withOwner $ \owner ->
            submit owner "add" (validAddition <> [("_method", "DELETE"), ("goto", "https://evil.example/")]) >>= assertRedirect ("/b/" <> bearerOf owner <> "?added")
        ]

proposedTests :: TestTree
proposedTests =
    testGroup
        "Articles from other applications"
        [ testCase "the address fills the form with escaped texts and adds nothing" . withOwner $ \owner -> do
            contributor <- addLink owner (permitting [AddArticles])
            unchanged owner . forM_ [(holder, path) | holder <- [owner, contributor], path <- ["", "/add"]] $ \(holder, path) -> do
                page <- openAt holder (path <> "?url=%22%3E%3Cscript%3E&title=%3Ci%3E")
                assertStatus 200 page
                page `contains` ["value=\"&quot;&gt;&lt;script&gt;\"", "value=\"&lt;i&gt;\""]
                page `lacks` ["<script", "<i>", "nothing was added", "must be"]
                assertSingleBearer holder page
        , testCase "a holder without the form gets the usual page" . withOwner $ \owner -> do
            store owner [stored]
            usedUp <- addLink owner (permitting [AddArticles]){additionsLeft = Just 0}
            reader <- addLink owner (permitting (allBut [AddArticles]))
            single <- addLink owner (permitting everything){onlyFor = Just stored}
            forM_ [usedUp, reader, single] $ \holder -> do
                usual <- open holder
                assertStatus 200 usual
                openAt holder "?url=https%3A%2F%2Fexample.com%2Fnew&title=New" >>= assertSameResponse usual
        ]

rejectedTests :: TestTree
rejectedTests =
    testGroup
        "Rejected additions"
        [ testCase "a reader learns that the collection already contains the URL and keeps the submitted values" . withOwner $ \owner -> do
            store owner [stored]
            reader <- addLink owner (permitting [ReadArticles, AddArticles])
            unchanged owner . forM_ [owner, reader] $ \holder -> do
                rejected <- submit holder "add" [("url", " HTTPS://EXAMPLE.com:443/1"), ("title", script)]
                assertStatus 409 rejected
                rejected `contains` ["This collection already contains an article with this URL, so nothing was added. The article keeps its title.", "value=\" HTTPS://EXAMPLE.com:443/1\"", escapedScript, ">Stored article</a>"]
                rejected `lacks` ["<script", "Your article was added", "The URL must be", "The title must"]
                assertSingleBearer holder rejected
        , testCase "a full collection rejects new and stored URLs alike and keeps the submitted values" . withOwner $ \first -> do
            let owner = full first
            store owner [stored]
            contributor <- addLink owner (permitting [AddArticles])
            unchanged owner . forM_ [(owner, contains), (contributor, lacks)] $ \(holder, containsOrLacks) -> do
                repeated <- submit holder "add" [("url", storedUrl), ("title", script)]
                assertStatus 409 repeated
                repeated `contains` ["This collection is full, so nothing was added.", "value=\"" <> storedUrl <> "\"", escapedScript]
                repeated `lacks` ["<script", "already contains", "Your article was added"]
                repeated `containsOrLacks` ["Stored article"]
                assertSingleBearer holder repeated

                fresh <- submit holder "add" [("url", "https://example.com/2"), ("title", script)]
                assertSameResponse repeated (replaced "https://example.com/2" storedUrl fresh)
        , testCase "invalid and empty fields are rejected with escaped values and store nothing" . withOwner $ \owner -> do
            contributor <- addLink owner (permitting [AddArticles])
            unchanged owner $ do
                rejected <- submit owner "add" [("url", script), ("title", "")]
                assertStatus 422 rejected
                rejected `contains` ["The URL must be", "The title must", escapedScript]
                rejected `lacks` ["<script"]
                invisible <- submit contributor "add" [("url", "https://example.com/new"), ("title", "\x200b\x3164")]
                assertStatus 422 invisible
                invisible `contains` ["The title must"]
        , testCase "the longest input within the limits of both fields is validated" . withOwner $ \owner -> do
            let fourBytes count = Text.replicate count "\x1F434"
            submit owner "add" [("url", fourBytes 8192), ("title", fourBytes 4096)] >>= assertStatus 422
        , testCase "a permitted addition beside a writer stores nothing" . withOwner $ \owner -> unchanged owner $ do
            busy <- holdWriteLock owner (submit owner "add" validAddition)
            assertBusy busy
            busy `contains` ["The collection is busy. Please try again in a moment."]
        , testCase "the server is busy if it can’t show the page with an invalid addition" . withOwner $ \owner ->
            heldAfterFirstTransaction owner (\held -> submit held "add" invalidAddition) >>= assertBusy
        ]
  where
    script = "\"><script>alert(1)</script>"
    escapedScript = "value=\"&quot;&gt;&lt;script&gt;alert(1)&lt;/script&gt;\""

bodyTests :: TestTree
bodyTests =
    testGroup
        "Incomplete bodies"
        [ testCase "an undecodable or oversized body is rejected" . withOwner $ \owner -> do
            submitBody owner "add" "url=%FF&title=x" >>= assertStatus 400
            submitBody owner "add" (ByteString.replicate (160 * 1024 + 1) 0x61) >>= assertStatus 413
        , testCase "a form that is cut off on the connection stores nothing" . withOwner $ \owner -> do
            let form declared = request "POST" ("/b/" <> encodeUtf8 (bearerOf owner) <> "/add") ["Content-Length: " <> Char8.pack (show declared)] body
            testWithApplicationSettings (serverSettings ignoreMessages defaultSettings) (pure (serverOf owner)) $ \port -> do
                unchanged owner (exchangeBytes (fromIntegral port) (form (ByteString.length body + 1)) >>= (@?= ""))
                exchange (fromIntegral port) (form (ByteString.length body)) >>= (@?= 303) . exchangeStatus
        , testCase "a body without a declared length or with a different one stores nothing" . withOwner $ \owner ->
            unchanged owner . forM_ [(ChunkedBody, 411), (KnownLength (size + 1), 400), (KnownLength (size - 1), 400)] $ \(declared, status) -> do
                form <- formTo owner "/add" body
                response <- respond owner form{requestBodyLength = declared}
                (show declared, exchangeStatus response) @?= (show declared, status)
        ]
  where
    body = "url=https%3A%2F%2Fexample.com%2Fnew&title=New"
    size = fromIntegral (ByteString.length body)

limitTests :: TestTree
limitTests =
    testGroup
        "Limited links"
        [ testCase "a link for one article stores only the first of two submissions, and explains every later one instead of showing the form" . forM_ [[AddArticles], [ReadArticles, AddArticles]] $ \chosen -> withOwner $ \owner -> do
            store owner [stored]
            holder <- addLink owner (permitting chosen){additionsLeft = Just 1}

            invalid <- submit holder "add" invalidAddition
            assertStatus 422 invalid
            invalid `contains` ["This link can add at most 1 more article.", urlField]
            submit holder "add" validAddition >>= assertStatus 303
            receipt <- openAt holder "?added"
            receipt `contains` ["Your article was added", "add any more articles.</p>"]
            receipt `lacks` [urlField, "nothing was added"]

            unchanged owner . forM_ [(url, title) | url <- ["https://example.com/new", "https://example.com/unseen", storedUrl, "\"><i>", ""], title <- ["New", "\"><b>", ""]] $ \(url, title) -> do
                (rejected, requests) <- submitFinding (Just "Found") holder [("url", url), ("title", title)]
                assertStatus 409 rejected
                requests @?= []
                rejected `contains` ["add any more articles, so nothing was added now. If you clicked twice,"]
                rejected `lacks` [urlField, "<i>", "<b>", "already contains", "must be", "Your article was added"]
                [(attribute "value" input, attribute "dir" input) | input <- elements ["input"] (pageOf rejected), isJust (attribute "readonly" input)] @?= [(Just text, Just "auto") | text <- [url, title], text /= ""]
        , testCase "a contributor gets the same responses for stored and new URLs until the link is used up and after that" . withOwner $ \owner -> do
            store owner [stored]
            contributor <- addLink owner (permitting (allBut [ReadArticles]))
            let submitAll urls = do
                    damage owner "UPDATE capability SET additions_left = 2 WHERE depth = 1"
                    concat <$> forM urls (\url -> map (replaced url storedUrl) <$> sequence [submit contributor "add" [("url", url), ("title", "Title")], openAt contributor "?added"])

            repeated <- submitAll (replicate 3 storedUrl)
            fresh <- submitAll ["https://example.com/2", "https://example.com/3", "https://example.com/4"]
            map exchangeStatus repeated @?= [303, 200, 303, 200, 409, 200]
            zipWithM_ assertSameResponse repeated fresh
        , testCase "a submission gets the page of the used-up link if another one takes the last addition before this page is read" $
            -- The grant is checked first, and a stored URL without a title is found in the second transaction.
            forM_ [([AddArticles], validAddition, 1), ([AddArticles], invalidAddition, 1), ([ReadArticles, AddArticles], [("url", storedUrl)], 2)] $ \(chosen, addition, transactions) -> withOwner $ \owner -> do
                store owner [stored]
                holder <- addLink owner (permitting chosen){additionsLeft = Just 1}
                (_, (rejected, _)) <- overtakenAt transactions holder (submit holder "add" [("url", "https://example.com/faster"), ("title", "Faster")]) $ \overtaken ->
                    submitFinding (Just "Found") overtaken addition
                assertStatus 409 rejected
                rejected `contains` ["so nothing was added now."]
                rejected `lacks` [urlField, "already contains"]
        ]

deniedTests :: TestTree
deniedTests =
    testGroup
        "Denied additions"
        [ testCase "a holder who may not add gets the same response for any input, also beside a writer or a corrupt article, and causes no request" . withOwner $ \owner -> do
            store owner [stored]
            holders <- withoutAdditions owner
            let additions = [validAddition, invalidAddition, [("url", "https://example.com/new")], [("url", storedUrl)], [("url", "")]]
                denied = forM_ [(holder, addition) | holder <- holders <> map full holders, addition <- additions] $ \(holder, addition) -> do
                    (response, requests) <- submitFinding (Just "Found") holder addition
                    assertDenied response
                    requests @?= []

            unchanged owner denied
            holdWriteLock owner denied
            storeCorrupt owner (numberedArticle 9)
            denied
        , testCase "a link that expires during its addition is denied" . withOwner $ \owner -> do
            store owner [stored]
            holder <- addLink owner (permitting [ReadArticles, AddArticles]){until = day 3}
            -- Each transaction samples the clock once: the description, the addition of valid input, and after a rejection both reads of the page.
            let storedAddition = [("url", storedUrl), ("title", "Again")]
            unchanged owner . forM_ [(validAddition, 1), (storedAddition, 1), (storedAddition, 2), (storedAddition, 3), (invalidAddition, 1), (invalidAddition, 2)] $ \(addition, samples) -> do
                clock <- clockWithSamples samples (day 2) (day 3)
                submit (holder `withClock` clock) "add" addition >>= assertDenied
        , testCase "a link that is revoked while the server finds the title is denied" . forM_ [Just "Found", Nothing] $ \found -> withOwner $ \owner -> do
            holder <- addLink owner (permitting [ReadArticles, AddArticles])
            submit (withTitles (\_ -> titled found <$ removeLink holder) holder) "add" [("url", "https://example.com/new")] >>= assertDenied
            openAt owner "?all" >>= (`contains` ["No articles yet."])
        ]
  where
    withoutAdditions owner = do
        single <- addLink owner (permitting everything){onlyFor = Just stored}
        reader <- addLink owner (permitting (allBut [AddArticles]))
        expired <- addLink owner (permitting [AddArticles]){until = day 1}
        revoked <- addLink owner (permitting [AddArticles])
        removeLink revoked
        pure [single, reader, expired, revoked, stranger owner, owner{bearerOf = "v2.malformed"}]

titleTests :: TestTree
titleTests =
    testGroup
        "Titles of pages"
        [ testCase "an addition without a title gets the one of its page or its URL, with the response of an entered title" . withOwner $ \owner -> do
            contributor <- addLink owner (permitting [AddArticles])
            let titles = [] : [[("title", text)] | text <- ["", " \n", "\x200b\x3164", Text.replicate 501 "\x200b"]]
            forM_ (zip [1 :: Int ..] [(holder, title, hasTitle) | holder <- [owner, contributor], title <- titles, hasTitle <- [True, False]]) $ \(number, (holder, title, hasTitle)) -> do
                let site = "site" <> Text.show number <> ".example"
                entered <- submit holder "add" [("url", "https://" <> site <> "/entered"), ("title", "Entered")]
                assertStatus 303 entered
                (response, requests) <- submitFinding (if hasTitle then Just ("Page of <" <> site <> ">") else Nothing) holder (("url", "https://" <> site <> "/empty") : title)
                assertSameResponse entered response
                requests @?= ["https://" <> site <> "/empty"]
                openAt owner "?all" >>= (`contains` [">" <> (if hasTitle then "Page of &lt;" <> site <> "&gt;" else "https://" <> site <> "/empty") <> "</a>"])
        , testCase "an entered title and invalid input cause no request" . withOwner $ \owner -> do
            let long = Text.replicate 501 "a"
            unchanged owner
                . forM_
                    [ ("", "", ["The URL must be"], ["The title can have"])
                    , ("", long, ["The URL must be", "The title can have"], ["must contain text"])
                    , ("https://example.com/new", long, ["The title can have"], ["The URL must be"])
                    , ("https://example.com/new", "\0", ["The title can have"], ["The URL must be"])
                    ]
                $ \(url, title, messages, others) -> do
                    (rejected, requests) <- submitFinding (Just "Found") owner [("url", url), ("title", title)]
                    assertStatus 422 rejected
                    requests @?= []
                    rejected `contains` messages
                    rejected `lacks` others
            (response, requests) <- submitFinding (Just "Found") owner validAddition
            assertStatus 303 response
            requests @?= []
            openAt owner "?all" >>= (`contains` [">New</a>"])
        , testCase "a reader learns about a stored URL without a request, and any other holder gets the response for a new one" . withOwner $ \owner -> do
            store owner [stored]
            contributor <- addLink owner (permitting (allBut [ReadArticles]))
            unchanged owner $ do
                (rejected, requests) <- submitFinding (Just "Found") owner [("url", storedUrl)]
                assertStatus 409 rejected
                requests @?= []
                rejected `contains` ["This collection already contains an article with this URL", ">Stored article</a>"]
            forM_ [Just "Found", Nothing] $ \found -> do
                (repeated, storedRequests) <- submitFinding found contributor [("url", storedUrl)]
                (fresh, freshRequests) <- submitFinding found contributor [("url", "https://example.com/fresh")]
                (storedRequests, freshRequests) @?= ([storedUrl], ["https://example.com/fresh"])
                assertSameResponse repeated fresh
            openAt owner "?all" >>= (`contains` [">Stored article</a>", ">Found</a>"])
        , testCase "a full collection rejects a URL without a title before a request" . withOwner $ \first -> do
            let owner = full first
            store owner [stored]
            contributor <- addLink owner (permitting [AddArticles])
            unchanged owner . forM_ ((,) <$> [owner, contributor] <*> [storedUrl, "https://example.com/new"]) $ \(holder, url) -> do
                (rejected, requests) <- submitFinding (Just "Found") holder [("url", url)]
                assertStatus 409 rejected
                requests @?= []
                rejected `contains` ["This collection is full, so nothing was added."]
        , testCase "additions that wait for their pages block neither each other nor the page of the collection" . withOwner $ \owner -> do
            arrived <- newEmptyMVar
            waiting <- forM ["a", "b", "c", "d", "e", "f", "g", "h", "i", "j"] $ \name -> do
                answered <- newEmptyMVar
                response <- newEmptyMVar
                _ <- forkIO (submit (withTitles (\_ -> putMVar arrived () >> takeMVar answered) owner) "add" [("url", "https://" <> name <> ".example/")] >>= putMVar response)
                pure (name, answered, response)
            forM_ waiting $ \_ -> takeMVar arrived
            openAt owner "?all" >>= (`contains` ["No articles yet."])
            forM_ waiting $ \(name, answered, response) -> do
                putMVar answered Nothing
                status <- exchangeStatus <$> takeMVar response
                (name, status) @?= (name, 303)
            openAt owner "?all" >>= (`contains` [">https://" <> name <> ".example/</a>" | (name, _, _) <- waiting])
        , testCase "every page with the add form says that the title is optional" . withOwner $ \owner -> do
            store owner [stored]
            holder <- addLink owner (permitting [ReadArticles, AddArticles, ChangeTitles, ChangeReadState])
            issuer <- addLink owner (permitting [ReadArticles, AddArticles, Delegate])
            let asHolder action server = action (server holder)
                pages =
                    [ (200, asHolder open)
                    , (200, asHolder (`openAt` "/link"))
                    , (200, asHolder (`openAt` "/links"))
                    , (200, asHolder (`openAt` "/delete-collection"))
                    , (409, \server -> submit (server holder) "add" [("url", storedUrl), ("title", "Again")])
                    , (409, \server -> submit (server holder) "edit" (edit stored "9" "Stale"))
                    , (409, \server -> submit (server holder) "state" (mark stored "9" "read"))
                    , (409, \server -> submit (server issuer) "link" [("permission", "read"), ("scope", identifierOf (numberedArticle 9)), ("days", "7")])
                    ]
            forM_ pages $ \(status, page) -> forM_ [(withTitles (const (pure Nothing)), contains), (id, lacks)] $ \(server, containsOrLacks) -> do
                response <- page server
                assertStatus status response
                response `containsOrLacks` ["Title (optional)"]
        ]

-- | Submit to a server that finds this title, or none, at every page, and return the response with the requested URLs.
submitFinding :: Maybe Text -> Holder -> [(Text, Text)] -> IO (Exchange, [Text])
submitFinding found holder fields = do
    requests <- newIORef []
    response <- submit (withTitles (\url -> titled found <$ modifyIORef' requests (renderWebUrl url :)) holder) "add" fields
    (response,) <$> readIORef requests

titled :: Maybe Text -> Maybe Title
titled = fmap (valid . mkTitle)

-- | The same person on a server on which one article fills a collection.
full :: Holder -> Holder
full holder = holder{hostOf = (hostOf holder){hostQuota = 1}}

stored :: Article
stored = article 1 "Stored article"

storedUrl :: Text
storedUrl = renderWebUrl (articleUrl stored)

validAddition, invalidAddition :: [(Text, Text)]
validAddition = [("url", "https://example.com/new"), ("title", "New")]
invalidAddition = [("url", ""), ("title", "")]

-- | Part of the add form only.
urlField :: Text
urlField = "name=\"url\""

-- | A response with one text in the place of another, which has to be as long because the length is one of the headers.
replaced :: Text -> Text -> Exchange -> Exchange
replaced before after response = response{exchangeBody = encodeUtf8 (Text.replace before after (decodeUtf8 (exchangeBody response)))}

-- | The response contains the address of no other link.
assertSingleBearer :: Holder -> Exchange -> Assertion
assertSingleBearer holder response = [found | (_, found) <- Text.breakOnAll "/b/" (decodeUtf8 (exchangeBody response)), not (("/b/" <> bearerOf holder) `Text.isPrefixOf` found)] @?= []
