{- |
Module      : AdditionTests
Description : Tests of the add form through the whole application

Each test submits the add form to the application, in process except for a form that is cut off on a real connection, with real collections in a temporary directory, and checks the redirect, the submission notice, the stored articles, and the 409, 422, 400, 411, 413, and 503 responses.
Every bearer that may not add must receive the invalid-link page for valid and invalid input.
A holder with ReadArticles must receive 409 with its page for a stored URL.
For any other holder, receipts for new and stored URLs must be identical, and its receipt page must show no stored article, count, or other bearer URL.
A full collection must answer every holder with AddArticles with 409 and its page, which differs between a new and a stored URL only in the submitted one.
-}
module AdditionTests (additionTests) where

import Control.Monad (forM_, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Config (Listener (..))
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Web.Server (application, serverSettings)
import Network.HTTP.Types (renderSimpleQuery)
import Network.Wai (Request (..), RequestBodyLength (..))
import Network.Wai.Handler.Warp (testWithApplicationSettings)
import RawHttp (RawResponse (..), exchange, exchangeBytes, request)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))
import WebFixtures

additionTests :: TestTree
additionTests =
    testGroup
        "Add form"
        [ testCase "the owner adds an article and sees it with the notice" . withCollections $ \_ host -> do
            owner <- newCollection host
            response <- submit host (ownerToken owner) [("url", "https://example.com/new"), ("title", "A new article")]
            exchangeStatus response @?= 303
            lookup "Location" (exchangeHeaders response) @?= Just ("/b/" <> encodeUtf8 (ownerToken owner) <> "?added")

            page <- runApplication (application ignoreMessages host) (pageRequest (ownerToken owner)){queryString = [("added", Nothing)]}
            assertContains (exchangeBody page) "Your article was submitted."
            assertContains (exchangeBody page) "A new article"
            plain <- ownerPage host owner
            assertMissing plain "Your article was submitted."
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
                mapM_ (assertMissing (exchangeBody rejected)) ["<script", "Your article was submitted.", "The URL must be", "The title must"]
                assertSingleBearer (exchangeBody rejected) holder
        , testCase "receipts for new and stored URLs are identical and reveal nothing to a contributor" . withCollections $ \_ host -> forM_ [Set.singleton AddArticles, Set.delete ReadArticles (Set.fromList [minBound .. maxBound])] $ \permissions -> do
            owner <- newCollection host
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Stored article" "https://example.com/stored" (day 1)
            contributor <- addGrant owner 2 permissions (WholeCollection (collectionIdentifier owner)) later

            fresh <- submit host contributor [("url", "https://example.com/fresh"), ("title", "Fresh")]
            stored <- submit host contributor [("url", "https://example.com/stored"), ("title", "Another title")]
            exchangeStatus stored @?= 303
            assertSameResponse stored fresh

            receipt <- runApplication (application ignoreMessages host) (pageRequest contributor){queryString = [("added", Nothing)]}
            assertContains (exchangeBody receipt) "Your article was submitted."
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
                    mapM_ (assertMissing (exchangeBody stored)) ["<script", "already contains", "Your article was submitted."]
                    assertListed (exchangeBody stored) "Stored article"
                    assertSingleBearer (exchangeBody stored) holder

                    fresh <- submit full holder (addition "https://example.com/unseen")
                    assertSameResponse stored fresh{exchangeBody = replaceValue "unseen" "stored" (exchangeBody fresh)}
                assertDenied full blind [validAddition, invalidAddition]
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

            page <- ownerPage host owner
            assertContains page "No articles yet."
        , testCase "an undecodable body gives 400 and an oversized one 413" . withCollections $ \_ host -> do
            owner <- newCollection host
            undecodable <- formRequest (ownerToken owner) "add" "url=%FF&title=x"
            runApplication (application ignoreMessages host) undecodable >>= (@?= 400) . exchangeStatus
            oversized <- formRequest (ownerToken owner) "add" (ByteString.replicate (160 * 1024 + 1) 0x61)
            runApplication (application ignoreMessages host) oversized >>= (@?= 413) . exchangeStatus
        , testCase "the longest input within the limits of both fields is validated" . withCollections $ \_ host -> do
            owner <- newCollection host
            let fourBytes count = encodeUtf8 (Text.replicate count "\x1F434")
            rejected <- submit host (ownerToken owner) [("url", fourBytes 8192), ("title", fourBytes 4096)]
            exchangeStatus rejected @?= 422
        , testCase "a form that is cut off on the connection stores nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            let body = "url=https%3A%2F%2Fexample.com%2Fnew&title=New"
                form size = request "POST" ("/b/" <> encodeUtf8 (ownerToken owner) <> "/add") ["Content-Length: " <> Char8.pack (show size)] body

            testWithApplicationSettings (serverSettings (Listener "127.0.0.1" 0) ignoreMessages) (pure (application ignoreMessages host)) $ \port -> do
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
                response <- runApplication (application ignoreMessages host) form{requestBodyLength = declared}
                (show declared, exchangeStatus response) @?= (show declared, status)

            page <- ownerPage host owner
            assertContains page "No articles yet."
        ]

submit :: CollectionHost -> Text -> [(ByteString, ByteString)] -> IO Exchange
submit host token fields = do
    form <- formRequest token "add" (renderSimpleQuery False fields)
    runApplication (application ignoreMessages host) form

-- | Replace the end of the submitted URL in the form.
replaceValue :: Text -> Text -> ByteString -> ByteString
replaceValue before after = encodeUtf8 . Text.replace (value before) (value after) . decodeUtf8
  where
    value name = "value=\"https://example.com/" <> name <> "\""

validAddition, invalidAddition :: [(ByteString, ByteString)]
validAddition = [("url", "https://example.com/new"), ("title", "New")]
invalidAddition = [("url", ""), ("title", "")]

-- | Each addition receives the same response as a malformed link.
assertDenied :: CollectionHost -> Text -> [[(ByteString, ByteString)]] -> Assertion
assertDenied host token additions = do
    reference <- runApplication (application ignoreMessages host) (pageRequest "v2.malformed")
    forM_ additions $ submit host token >=> assertSameResponse reference

-- | The page contains no bearer path other than the given bearer's own.
assertSingleBearer :: ByteString -> Text -> Assertion
assertSingleBearer html token =
    assertBool "another bearer URL appears" $
        all (ByteString.isPrefixOf (encodeUtf8 token)) (drop 1 (splitOn "/b/" html))
  where
    splitOn separator text = case ByteString.breakSubstring separator text of
        (before, rest)
            | ByteString.null rest -> [before]
            | otherwise -> before : splitOn separator (ByteString.drop (ByteString.length separator) rest)
