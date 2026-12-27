{- |
Module      : OpeningPageTests
Description : Tests of the page of an unopened one-time link and of the form that opens it

The pure tests read the rendered page as a tree of elements, and the other ones use real collections.
"FlowTests" submits the form as the page shows it.
-}
module OpeningPageTests (openingPageTests) where

import Control.Monad (forM, forM_, replicateM, (>=>))
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.List (nub)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Eselsohr.Capability (Permission (..))
import Eselsohr.Id (renderCollectionId)
import Eselsohr.Link (OpeningValue (..))
import Eselsohr.Store (DescribedUnopened (..))
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Web.OpeningPage (renderOpeningPage)
import Holders
import Markup
import Network.Wai (Request, requestMethod)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import WebFixtures
import Prelude hiding (until)

openingPageTests :: TestTree
openingPageTests = testGroup "Page that opens a one-time link" [renderedTests, requestTests, submissionTests, failureTests]

renderedTests :: TestTree
renderedTests =
    testGroup
        "Page"
        [ testCase "it says what an opening does, and when the link expires" $ do
            contents ["title", "h1"] page @?= ["One-time link - Eselsohr", "One-time link"]
            contents ["p"] page
                @?= [ "This link works only once, and only the button below uses it up. The button leads to a new address, which you have to save, for example as a bookmark."
                    , "If you are in a chat app, first open this page in the browser in which you want to use the new address."
                    , "This link expires within 3 days, on 2026-01-05 at 00:00 UTC, and so does the new address."
                    ]
        , testCase "its only form posts the value, and no link leads anywhere" $ do
            [(attribute "method" form, attribute "action" form, [(attribute "type" field, attribute "name" field, attribute "value" field) | field <- elements ["input"] [form]], contents ["button"] [form]) | form <- elements ["form"] page]
                @?= [(Just "post", Just "/b/token/open", [(Just "hidden", Just "opening", Just (Text.replicate 32 "2a"))], ["Open the link"])]
            elements ["a"] page @?= []
        ]
  where
    page = parsePage . LazyByteString.toStrict $ renderOpeningPage "token" (DescribedUnopened (day 1) (day 4)) (OpeningValue (ByteString.replicate 32 0x2a))

requestTests :: TestTree
requestTests =
    testGroup
        "Requests"
        [ testCase "every address of an unopened link shows the same page, whatever the link permits, and opens nothing" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 3])
            holders <- mapM (addLink owner . unopened) recipients
            let fixed holder = holder{hostOf = (hostOf holder){hostClock = pure (day 1), hostRandomBytes = \size -> pure (ByteString.replicate size 7)}}
                shownTo holder response = (exchangeStatus response, filter ((/= "Content-Length") . fst) (exchangeHeaders response), anonymous holder response)

            pages <- forM holders $ \holder -> forM (addressesOf holder) (fmap (shownTo holder) . respond (fixed holder))
            [(status, "One-time link" `Text.isInfixOf` body) | (status, _, body) <- nub (concat pages)] @?= [(200, True)]
            forM_ holders $ openWith 1 >=> assertStatus 303
        , testCase "each requested page has a value of its own" . withUnopened $ \_ holder -> do
            values <- replicateM 10 (open holder >>= valueOf)
            map Text.length (nub values) @?= replicate 10 64
        , testCase "an expired or revoked link is denied, although nobody has opened it" . withOwner $ \owner -> do
            expired <- addLink owner (unopened (permitting [ReadArticles])){until = day 1}
            revoked <- addLink owner (unopened (permitting [ReadArticles]))
            removeLink revoked
            forM_ [expired, revoked] $ \holder -> do
                forM_ (addressesOf holder) $ respond holder >=> assertDenied
                openWith 1 holder >>= assertDenied
        ]

submissionTests :: TestTree
submissionTests =
    testGroup
        "Submissions"
        [ testCase "the form leads to a new address with a notice, where the link shows what it permits, and the previous address is invalid" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 3])
            forM_ recipients $ \link -> do
                usual <- addLink owner link
                previous <- addLink owner (unopened link)
                value <- open previous >>= valueOf
                holder <- submit previous "open" [("opening", value)] >>= opened previous
                assertBool "the address stays the same" (bearerOf holder /= bearerOf previous)

                page <- open holder
                assertStatus 200 page
                expected <- open usual
                anonymous holder page @?= anonymous usual expected
                noticed <- openAt holder "?opened"
                [content notice | notice <- elements ["p"] (pageOf noticed), attribute "class" notice == Just "notice"]
                    @?= ["Keep the address of this page, for example as a bookmark. It works for everyone who has it, but the one-time link no longer does."]
                open previous >>= (`contains` ["A one-time link stops working once someone opens it and gets a new address. If you have that address, use it. If not, tell the person who sent you the link."])
                forM_ (addressesOf previous) $ respond previous >=> assertDenied
        , testCase "a repeated submission leads to the same address, and one from another page to none" . withUnopened $ \owner previous -> do
            response <- openWith 1 previous
            holder <- opened previous response
            openWith 1 previous >>= assertSameResponse response
            holdWriteLock (collectionOf owner) (openWith 1 previous) >>= assertSameResponse response
            openWith 2 previous >>= assertDenied
            openWith 1 holder >>= assertDenied

            removeLink holder
            openWith 1 previous >>= assertDenied
        , testCase "a submission also succeeds if the same one opens the link meanwhile, or did so in spite of a fault" $
            -- The description samples the clock first, and the opening follows, which can’t write to a file that was replaced.
            forM_ [1, 2] $ \transaction -> withUnopened $ \_ unaware -> do
                (holder, logged) <- logging unaware
                (expected, overtaken) <- overtakenAt transaction (collectionOf holder) (hostOf holder) (openWith 1 holder) $ \behind -> openWith 1 holder{hostOf = behind}
                assertStatus 303 expected
                assertSameResponse expected overtaken
                logged >>= (@?= [])
        , testCase "a submission from another page that is overtaken is denied" . withUnopened $ \_ holder -> do
            (_, overtaken) <- overtakenAt 1 (collectionOf holder) (hostOf holder) (openWith 1 holder) $ \behind -> openWith 2 holder{hostOf = behind}
            assertDenied overtaken
        , testCase "a missing, repeated, or malformed value opens nothing" . withUnopened $ \_ holder -> do
            let value = encodeUtf8 (opening 1)
            forM_ ["", "opening=", "Opening=" <> value, "opening=" <> value <> "&opening=" <> value, "opening=" <> value <> "&opening=", "opening=" <> value <> "0", "opening=" <> ByteString.drop 1 value, "opening=" <> ByteString.replicate 64 0x41, "opening=+" <> ByteString.drop 1 value, "opening=%FF" <> ByteString.drop 1 value] $
                submitBody holder "open" >=> assertStatus 400
            openWith 1 holder >>= assertStatus 303
        , testCase "every other submission with an unopened link is denied and changes nothing" . withUnopened $ \owner holder -> do
            let target = identifierOf (numberedArticle 1)
            unchanged owner
                . forM_
                    [ ("add", [("url", "https://example.com/"), ("title", "New")])
                    , ("add", [("url", ""), ("title", "")])
                    , ("edit", [("edition", target <> ".0"), ("title", "New")])
                    , ("state", [("read", target <> ".0")])
                    , ("delete", [("article", target)])
                    , ("link", [("permission", "read"), ("scope", "collection"), ("days", "7")])
                    , ("links", [("link", target)])
                    , ("delete-collection", [("confirm", "yes")])
                    ]
                $ \(action, fields) -> submit holder action fields >>= assertDenied
            openWith 1 holder >>= assertStatus 303
        , testCase "a link that can’t be opened is denied, also while another connection writes" . withOwner $ \owner -> do
            usual <- addLink owner (permitting everything)
            expired <- addLink owner (unopened (permitting everything)){until = day 1}
            unknown <- stranger owner
            let denied = forM_ [owner{bearerOf = "v2.malformed"}, owner, usual, expired, unknown] $ openWith 1 >=> assertDenied
            denied
            holdWriteLock (collectionOf owner) denied
            forM_ [owner, usual] $ open >=> assertStatus 200
        ]

failureTests :: TestTree
failureTests =
    testGroup
        "Failures"
        [ testCase "a busy collection advises to send the form again, which then opens the link" . forM_ [holdExclusive, holdWriteLock] $ \hold -> withUnopened $ \owner unaware -> do
            (holder, logged) <- logging unaware
            busy <- hold (collectionOf owner) (openWith 1 holder)
            assertBusy busy
            busy `contains` ["The collection is busy.", "let the browser send the form again"]
            logged >>= (@?= [])
            openWith 1 holder >>= assertStatus 303
        , testCase "an opening that can’t be written has the same advice and one message for the operator, and leaves the link unopened" . withUnopened $ \owner unaware -> do
            (holder, logged) <- logging unaware
            damage (collectionOf owner) "CREATE TRIGGER reject_opening BEFORE UPDATE ON capability BEGIN SELECT RAISE(ABORT, 'rejected'); END"
            failed <- openWith 1 holder
            assertStatus 500 failed
            failed `contains` ["let the browser send the form again"]
            logged >>= (@?= ["Collection " <> renderCollectionId (collectionIdentifier (collectionOf owner)) <> " is unavailable."])

            damage (collectionOf owner) "DROP TRIGGER reject_opening"
            open holder >>= valueOf >>= (@?= 64) . Text.length
            openWith 1 holder >>= assertStatus 303
        , testCase "a repeated submission also gets the advice if the opened link can’t be read" . withUnopened $ \owner holder -> do
            openWith 1 holder >>= assertStatus 303
            damage (collectionOf owner) "UPDATE capability SET expires_at = NULL WHERE one_time = 'opened'"
            failed <- openWith 1 holder
            assertStatus 500 failed
            failed `contains` ["let the browser send the form again"]
            openWith 2 holder >>= assertDenied
        , testCase "a link that expires during its opening is denied" . withOwner $ \owner -> do
            holder <- addLink owner (unopened (permitting [ReadArticles])){until = day 3}
            clock <- clockWithSamples 1 (day 2) (day 3)
            openWith 1 (holder `withClock` clock) >>= assertDenied
        ]

-- | The owner of a collection with one article, and the holder of an unopened link that can do everything.
withUnopened :: (Holder -> Holder -> IO a) -> IO a
withUnopened use = withOwner $ \owner -> do
    store owner [numberedArticle 1]
    addLink owner (unopened (permitting everything)) >>= use owner

-- | Links that can do everything, only read, only add, delete one article, or do nothing.
recipients :: [Link]
recipients =
    [ permitting everything
    , permitting [ReadArticles]
    , permitting [AddArticles]
    , (permitting [DeleteArticles]){onlyFor = Just (numberedArticle 1)}
    , permitting []
    ]

-- | A value for each number from 0 to 9, as the form contains it.
opening :: Int -> Text
opening number = Text.replicate 64 (Text.show number)

openWith :: Int -> Holder -> IO Exchange
openWith number holder = submit holder "open" [("opening", opening number)]

-- | A GET and a HEAD request for each address of a link, with and without queries.
addressesOf :: Holder -> [Request]
addressesOf holder =
    [ (requestTo holder (path <> query)){requestMethod = method}
    | method <- ["GET", "HEAD"]
    , path <- ["", "/add", "/edit", "/state", "/delete", "/link", "/links", "/delete-collection", "/open"]
    , query <- ["", "?opened&all", "?opening=" <> opening 1]
    ]

valueOf :: Exchange -> IO Text
valueOf response = case [value | field <- elements ["input"] (pageOf response), attribute "name" field == Just "opening", Just value <- [attribute "value" field]] of
    [value] -> pure value
    values -> assertFailure ("found " <> show (length values) <> " values")

-- | The same person after the opening with this response, which redirects to the new address.
opened :: Holder -> Exchange -> IO Holder
opened holder response = case (exchangeStatus response, lookup "Location" (exchangeHeaders response) >>= Text.stripPrefix "/b/" . decodeUtf8 >>= Text.stripSuffix "?opened") of
    (303, Just bearer) -> pure holder{bearerOf = bearer}
    outcome -> assertFailure ("no redirect to an opened link, but " <> show (fmap isJust outcome))

-- | A page without the secret of its holder.
anonymous :: Holder -> Exchange -> Text
anonymous holder = Text.replace (bearerOf holder) "BEARER" . decodeUtf8 . exchangeBody
