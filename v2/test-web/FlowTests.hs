{- |
Module      : FlowTests
Description : Whole flows through the forms that the pages offer

Each flow starts at a bearer URL and takes every other request from the page it has received, like a browser without scripts.
It fills in the visible fields of a form, submits them with the hidden ones to the action of the form, and follows the redirect.
The flows know no route and no hidden field, so they fail if a page and the route of its form disagree.
-}
module FlowTests (flowTests) where

import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (UTCTime (..), fromGregorian)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Store.Runtime (CollectionHost)
import Eselsohr.Web.Server (application)
import Network.HTTP.Types (decodePath, renderSimpleQuery)
import Network.Wai (Request, defaultRequest, pathInfo, queryString)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import WebFixtures

flowTests :: TestTree
flowTests =
    testGroup
        "Flows"
        [ testCase "the owner adds, renames, reads, and deletes an article" . withCollections $ \_ host -> do
            owner <- newCollection host

            added <- open host ("/b/" <> ownerToken owner) >>= submit host "Add" [("url", "https://example.com/a?b=1&c=2"), ("title", "\"First\" & <only>")]
            links added @?= [("https://example.com/a?b=1&c=2", "\"First\" & <only>")]
            renamed <- submit host "Change title" [("title", "Second")] added
            links renamed @?= [("https://example.com/a?b=1&c=2", "Second")]
            read' <- submit host "Mark as read" [] renamed
            unread <- submit host "Mark as unread" [] read'
            map formButton (forms unread) @?= map formButton (forms added)

            deleted <- submit host "Delete" [] unread
            links deleted @?= []
            map formButton (forms deleted) @?= ["Add"]
        , testCase "a contributor adds an article, and a holder who can’t see it deletes it" . withCollections $ \_ host -> do
            owner <- newCollection host
            contributor <- addGrant owner 1 (Set.singleton AddArticles) (WholeCollection (collectionIdentifier owner)) later
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Target" "https://example.com/target" (UTCTime (fromGregorian 2026 1 1) 0)
            holder <- addGrant owner 2 (Set.singleton DeleteArticles) (OneArticle (collectionIdentifier owner) target) later

            receipt <- open host ("/b/" <> contributor) >>= submit host "Add" [("url", "https://example.com/new"), ("title", "New")]
            (links receipt, map formButton (forms receipt)) @?= ([], ["Add"])
            notice <- open host ("/b/" <> holder) >>= submit host "Delete" []
            assertBool "no deletion notice" ("The article was deleted." `Text.isInfixOf` notice)
            remaining <- open host ("/b/" <> ownerToken owner)
            links remaining @?= [("https://example.com/new", "New")]
        ]
  where
    later = UTCTime (fromGregorian 2100 1 1) 0

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

-- | The page at a path of the application.
open :: CollectionHost -> Text -> IO Text
open host path = do
    page <- runApplication (application ignoreMessages host) (requestFor path defaultRequest)
    exchangeStatus page @?= 200
    pure (decodeUtf8 (exchangeBody page))

-- | Fill in the only form of the page with this button, submit it, and open the page that the redirect names.
submit :: CollectionHost -> Text -> [(ByteString, Text)] -> Text -> IO Text
submit host button typed page = do
    form <- case filter ((== button) . formButton) (forms page) of
        [form] -> pure form
        found -> assertFailure ("found " <> show (length found) <> " forms with the button " <> show button)
    formMethod form @?= "post"
    assertBool "the form lacks a field" (all ((`elem` map fst (formFields form)) . fst) typed)

    let fields = [(name, encodeUtf8 (fromMaybe value (lookup name typed))) | (name, value) <- formFields form]
    request <- requestFor (formAction form) <$> formRequest "" "" (renderSimpleQuery False fields)
    response <- runApplication (application ignoreMessages host) request
    exchangeStatus response @?= 303
    maybe (assertFailure "the response names no location") (open host . decodeUtf8) (lookup "Location" (exchangeHeaders response))

requestFor :: Text -> Request -> Request
requestFor path request = request{pathInfo = segments, queryString = query}
  where
    (segments, query) = decodePath (encodeUtf8 path)

------------------------------------------------------------------------
-- Pages
------------------------------------------------------------------------

data Form = Form
    { formMethod :: Text
    , formAction :: Text
    , formFields :: [(ByteString, Text)]
    , formButton :: Text
    }

forms :: Text -> [Form]
forms page = [Form (attribute "method" form) (attribute "action" form) (map field (elements "input" form)) (Text.concat (map content (elements "button" form))) | form <- elements "form" page]
  where
    field input = (encodeUtf8 (attribute "name" input), attribute "value" input)

-- | The address and the text of each link.
links :: Text -> [(Text, Text)]
links page = [(attribute "href" link, content link) | link <- elements "a" page]

-- | The text from each start tag of this name to the end tag, or to the end of the page for an element without one.
elements :: Text -> Text -> [Text]
elements name = map (fst . Text.breakOn ("</" <> name <> ">")) . drop 1 . Text.splitOn ("<" <> name <> " ")

-- | The value of an attribute in the start tag of an element, or empty text if it is missing.
attribute :: Text -> Text -> Text
attribute name element = unescape . Text.takeWhile (/= '"') . Text.drop (Text.length start) . snd . Text.breakOn start $ " " <> Text.takeWhile (/= '>') element
  where
    start = " " <> name <> "=\""

content :: Text -> Text
content = unescape . Text.drop 1 . Text.dropWhile (/= '>')

unescape :: Text -> Text
unescape text = foldl' (\result (entity, character) -> Text.replace entity character result) text [("&lt;", "<"), ("&gt;", ">"), ("&quot;", "\""), ("&#39;", "'"), ("&amp;", "&")]
