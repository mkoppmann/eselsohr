{- |
Module      : OpeningPageTests
Description : Tests of the page of an unopened one-time link and of the form that opens it

The pure tests read the rendered page as a tree of elements, and the other ones use real collections.
"FlowTests" submits the form as the page shows it.
-}
module OpeningPageTests (openingPageTests) where

import Control.Monad (forM, forM_, replicateM, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.List (nub)
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Eselsohr.Article (Article (..))
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Id (renderArticleId, renderCollectionId)
import Eselsohr.Link (OpeningValue (..))
import Eselsohr.Store (DescribedUnopened (..))
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Web.OpeningPage (renderOpeningPage)
import Markup
import Network.Wai (Request, pathInfo, queryString, requestMethod)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import WebFixtures

openingPageTests :: TestTree
openingPageTests = testGroup "Page that opens a one-time link" [renderedTests, requestTests, submissionTests, failureTests]

renderedTests :: TestTree
renderedTests =
    testGroup
        "Page"
        [ testCase "it says what an opening does, and when the link expires" $ do
            map content (elements ["title", "h1"] page) @?= ["One-time link - Eselsohr", "One-time link"]
            map content (elements ["p"] page)
                @?= [ "This link works only once, and only the button below uses it up. The button leads to a new address, which you have to save, for example as a bookmark."
                    , "If you are in a chat app, first open this page in the browser in which you want to use the new address."
                    , "This link expires within 3 days, on 2026-01-05 at 00:00 UTC, and so does the new address."
                    ]
        , testCase "its only form posts the value, and no link leads anywhere" $ do
            [(attribute "method" form, attribute "action" form, [(attribute "type" field, attribute "name" field, attribute "value" field) | field <- elements ["input"] [form]], map content (elements ["button"] [form])) | form <- elements ["form"] page]
                @?= [(Just "post", Just "/b/token/open", [(Just "hidden", Just "opening", Just (Text.replicate 32 "2a"))], ["Open the link"])]
            elements ["a"] page @?= []
        ]
  where
    page = parsePage . LazyByteString.toStrict $ renderOpeningPage "token" (DescribedUnopened (day 1) (day 4)) (OpeningValue (ByteString.replicate 32 0x2a))

requestTests :: TestTree
requestTests =
    testGroup
        "Requests"
        [ testCase "every address of an unopened link shows the same page, whatever the link permits, and opens nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map (numberedArticle . fromIntegral) [1 .. 3 :: Int])
            bearers <- recipients owner
            mapM_ (closeGrant owner) bearers
            let fixed = host{hostClock = pure (day 1), hostRandomBytes = \size -> pure (ByteString.replicate size 7)}
                shownTo bearer response = (exchangeStatus response, filter ((/= "Content-Length") . fst) (exchangeHeaders response), Text.replace bearer "BEARER" (decodeUtf8 (exchangeBody response)))

            pages <- forM bearers $ \bearer -> forM (addressesOf bearer) (fmap (shownTo bearer) . answerOf fixed)
            [(status, "One-time link" `Text.isInfixOf` body) | (status, _, body) <- nub (concat pages)] @?= [(200, True)]
            forM_ bearers $ \bearer -> submit host bearer (opening 1) >>= (@?= 303) . exchangeStatus
        , testCase "each requested page has a value of its own" . withUnopened $ \host _ bearer -> do
            values <- replicateM 10 (answerOf host (pageRequest bearer) >>= valueOf)
            map Text.length (nub values) @?= replicate 10 64
        , testCase "an expired or revoked link gets the page of an invalid one, although nobody has opened it" . withCollections $ \_ host -> do
            owner <- newCollection host
            expired <- addGrant owner 1 (Set.singleton ReadArticles) (whole owner) (day 1)
            revoked <- addGrant owner 2 (Set.singleton ReadArticles) (whole owner) later
            mapM_ (closeGrant owner) [expired, revoked]
            removeGrant owner revoked
            forM_ [expired, revoked] $ \bearer -> do
                forM_ (addressesOf bearer) $ answerOf host >=> assertInvalid host
                submit host bearer (opening 1) >>= assertInvalid host
        ]

submissionTests :: TestTree
submissionTests =
    testGroup
        "Submissions"
        [ testCase "the form leads to a new address with a notice, where the link shows what it permits, and the previous address is invalid" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map (numberedArticle . fromIntegral) [1 .. 3 :: Int])
            bearers <- recipients owner
            forM_ bearers $ \bearer -> do
                usual <- answerOf host (pageRequest bearer)
                closeGrant owner bearer
                value <- answerOf host (pageRequest bearer) >>= valueOf
                opened <- submit host bearer value >>= openedBearer
                assertBool "the bearer stays the same" (opened /= bearer)

                page <- answerOf host (pageRequest opened)
                (exchangeStatus page, Text.replace opened bearer (decodeUtf8 (exchangeBody page))) @?= (200, decodeUtf8 (exchangeBody usual))
                noticed <- answerOf host (pageRequest opened){queryString = [("opened", Nothing)]}
                [content notice | notice <- elements ["p"] (parsePage (exchangeBody noticed)), attribute "class" notice == Just "notice"]
                    @?= ["Keep the address of this page, for example as a bookmark. It works for everyone who has it, but the one-time link no longer does."]
                previous <- answerOf host (pageRequest bearer)
                assertContains (exchangeBody previous) "A one-time link stops working once someone opens it and gets a new address. If you have that address, use it. If not, tell the person who sent you the link."
                forM_ (addressesOf bearer) $ answerOf host >=> assertInvalid host
        , testCase "a repeated submission leads to the same address, and one from another page to none" . withUnopened $ \host owner bearer -> do
            first' <- submit host bearer (opening 1)
            opened <- openedBearer first'
            submit host bearer (opening 1) >>= assertSameResponse first'
            holdWriteLock owner (submit host bearer (opening 1)) >>= assertSameResponse first'
            submit host bearer (opening 2) >>= assertInvalid host
            submit host opened (opening 1) >>= assertInvalid host

            removeGrant owner opened
            submit host bearer (opening 1) >>= assertInvalid host
        , testCase "a submission also succeeds if the same one opens the link meanwhile, or did so in spite of a fault" . withCollections $ \_ host ->
            -- The description samples the clock first, and the opening follows, which can’t write to a file that was replaced.
            forM_ [1, 2] $ \transaction -> do
                owner <- newCollection host
                bearer <- unopenedLink owner
                (logMessage, logged) <- capturingMessages
                (expected, overtaken) <- overtakenAt transaction owner host (submit host bearer (opening 1)) $ \behind ->
                    submitLogging logMessage behind bearer "open" ("opening=" <> encodeUtf8 (opening 1))
                exchangeStatus expected @?= 303
                assertSameResponse expected overtaken
                logged >>= (@?= [])
        , testCase "a submission from another page that is overtaken gets the page of an invalid link" . withUnopened $ \host owner bearer -> do
            (_, overtaken) <- overtakenAt 1 owner host (submit host bearer (opening 1)) $ \behind -> submit behind bearer (opening 2)
            assertInvalid host overtaken
        , testCase "a missing, repeated, or malformed value gives 400 and opens nothing" . withUnopened $ \host _ bearer -> do
            let value = encodeUtf8 (opening 1)
            forM_ ["", "opening=", "Opening=" <> value, "opening=" <> value <> "&opening=" <> value, "opening=" <> value <> "&opening=", "opening=" <> value <> "0", "opening=" <> ByteString.drop 1 value, "opening=" <> ByteString.replicate 64 0x41, "opening=+" <> ByteString.drop 1 value, "opening=%FF" <> ByteString.drop 1 value] $
                submitLogging ignoreMessages host bearer "open" >=> (@?= 400) . exchangeStatus
            submit host bearer (opening 1) >>= (@?= 303) . exchangeStatus
        , testCase "every other submission with an unopened link is denied and changes nothing" . withUnopened $ \host owner bearer -> do
            let article = encodeUtf8 (renderArticleId (articleId (numberedArticle 1)))
            withUnchangedPage host owner . forM_ [("add", "url=https%3A%2F%2Fexample.com%2F&title=New"), ("add", "url=&title="), ("edit", "edition=" <> article <> ".0&title=New"), ("state", "read=" <> article <> ".0"), ("delete", "article=" <> article), ("link", "permission=read&scope=collection&days=7"), ("links", "link=" <> article), ("delete-collection", "confirm=yes")] $ \(action, body) ->
                submitLogging ignoreMessages host bearer action body >>= assertInvalid host
            submit host bearer (opening 1) >>= (@?= 303) . exchangeStatus
        , testCase "a link that can’t be opened gets the page of an invalid one, also while another connection writes" . withUnopened $ \host owner _ -> do
            usual <- addGrant owner 2 (Set.fromList [minBound .. maxBound]) (whole owner) later
            expired <- addGrant owner 3 (Set.fromList [minBound .. maxBound]) (whole owner) (day 1)
            closeGrant owner expired
            unknown <- unknownBearer owner
            let denied = forM_ ["v2.malformed", ownerToken owner, usual, expired, unknown] $ \bearer -> submit host bearer (opening 1) >>= assertInvalid host
            denied >> holdWriteLock owner denied
            forM_ [ownerToken owner, usual] $ \bearer -> answerOf host (pageRequest bearer) >>= (@?= 200) . exchangeStatus
        ]

failureTests :: TestTree
failureTests =
    testGroup
        "Failures"
        [ testCase "a busy collection gives 503 with the advice to send the form again, which then opens the link" . withCollections $ \_ host ->
            forM_ [holdExclusive, holdWriteLock] $ \hold -> do
                owner <- newCollection host
                bearer <- unopenedLink owner
                (logMessage, logged) <- capturingMessages
                busy <- hold owner (submitLogging logMessage host bearer "open" ("opening=" <> encodeUtf8 (opening 1)))
                (exchangeStatus busy, lookup "Retry-After" (exchangeHeaders busy)) @?= (503, Just "1")
                mapM_ (assertContains (exchangeBody busy)) ["The collection is busy.", "let the browser send the form again"]
                logged >>= (@?= [])
                submit host bearer (opening 1) >>= (@?= 303) . exchangeStatus
        , testCase "an opening that can’t be written gives 500 with the same advice and one operator message, and leaves the link unopened" . withUnopened $ \host owner bearer -> do
            (logMessage, logged) <- capturingMessages
            damage owner "CREATE TRIGGER reject_opening BEFORE UPDATE ON capability BEGIN SELECT RAISE(ABORT, 'rejected'); END"
            failed <- submitLogging logMessage host bearer "open" ("opening=" <> encodeUtf8 (opening 1))
            exchangeStatus failed @?= 500
            assertContains (exchangeBody failed) "let the browser send the form again"
            logged >>= (@?= ["Collection " <> renderCollectionId (collectionIdentifier owner) <> " is unavailable."])

            damage owner "DROP TRIGGER reject_opening"
            answerOf host (pageRequest bearer) >>= valueOf >>= (@?= 64) . Text.length
            submit host bearer (opening 1) >>= (@?= 303) . exchangeStatus
        , testCase "a repeated submission also gets the advice if the opened link can’t be read" . withUnopened $ \host owner bearer -> do
            submit host bearer (opening 1) >>= (@?= 303) . exchangeStatus
            damage owner "UPDATE capability SET expires_at = NULL WHERE one_time = 'opened'"
            failed <- submit host bearer (opening 1)
            exchangeStatus failed @?= 500
            assertContains (exchangeBody failed) "let the browser send the form again"
            submit host bearer (opening 2) >>= assertInvalid host
        , testCase "a link that expires during its opening gets the page of an invalid one" . withCollections $ \_ host -> do
            owner <- newCollection host
            bearer <- addGrant owner 1 (Set.singleton ReadArticles) (whole owner) (day 3)
            closeGrant owner bearer
            clock <- clockWithSamples 1 (day 2) (day 3)
            submit host{hostClock = clock} bearer (opening 1) >>= assertInvalid host
        ]

------------------------------------------------------------------------
-- Links
------------------------------------------------------------------------

whole :: Collection -> Scope
whole = WholeCollection . collectionIdentifier

-- | Links that can do everything, only read, only add, delete one article, or do nothing.
recipients :: Collection -> IO [Text]
recipients owner = forM (zip [1 ..] grants) $ \(seed, (permissions, scope)) -> addGrant owner seed (Set.fromList permissions) scope later
  where
    grants =
        [ ([minBound .. maxBound], whole owner)
        , ([ReadArticles], whole owner)
        , ([AddArticles], whole owner)
        , ([DeleteArticles], OneArticle (collectionIdentifier owner) (articleId (numberedArticle 1)))
        , ([], whole owner)
        ]

unopenedLink :: Collection -> IO Text
unopenedLink owner = do
    bearer <- addGrant owner 1 (Set.fromList [minBound .. maxBound]) (whole owner) later
    bearer <$ closeGrant owner bearer

-- | A collection with one article and an unopened link that can do everything.
withUnopened :: (CollectionHost -> Collection -> Text -> IO a) -> IO a
withUnopened use = withCollections $ \_ host -> do
    owner <- newCollection host
    addArticles owner [numberedArticle 1]
    unopenedLink owner >>= use host owner

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

-- | A value for each number from 0 to 9, as the form contains it.
opening :: Int -> Text
opening number = Text.replicate 64 (Text.show number)

-- | A GET and a HEAD request for each address of a bearer, with and without queries.
addressesOf :: Text -> [Request]
addressesOf bearer =
    [ (pageRequest bearer){requestMethod = method, pathInfo = ["b", bearer] <> segments, queryString = query}
    | method <- ["GET", "HEAD"]
    , segments <- [] : map pure ["add", "edit", "state", "delete", "link", "links", "delete-collection", "open"]
    , query <- [[], [("opened", Nothing), ("all", Nothing)], [("opening", Just (encodeUtf8 (opening 1)))]]
    ]

submit :: CollectionHost -> Text -> Text -> IO Exchange
submit host bearer value = submitLogging ignoreMessages host bearer "open" ("opening=" <> encodeUtf8 value)

submitLogging :: (Text -> IO ()) -> CollectionHost -> Text -> Text -> ByteString -> IO Exchange
submitLogging logMessage host bearer action body = formRequest bearer action body >>= runApplication (application logMessage host)

valueOf :: Exchange -> IO Text
valueOf response = case [value | field <- elements ["input"] (parsePage (exchangeBody response)), attribute "name" field == Just "opening", Just value <- [attribute "value" field]] of
    [value] -> pure value
    values -> assertFailure ("found " <> show (length values) <> " values")

-- | The bearer in the redirect after an opening.
openedBearer :: Exchange -> IO Text
openedBearer response = case (exchangeStatus response, lookup "Location" (exchangeHeaders response) >>= Text.stripPrefix "/b/" . decodeUtf8 >>= Text.stripSuffix "?opened") of
    (303, Just bearer) -> pure bearer
    outcome -> assertFailure ("no redirect to an opened link, but " <> show (fmap isJust outcome))

assertInvalid :: CollectionHost -> Exchange -> Assertion
assertInvalid host response = do
    reference <- answerOf host (pageRequest "v2.malformed")
    exchangeStatus reference @?= 404
    assertSameResponse reference response
