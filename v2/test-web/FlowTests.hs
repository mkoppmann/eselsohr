{- |
Module      : FlowTests
Description : Whole flows through the forms that the pages offer

Each flow starts at a bearer URL and takes every other request from the page it has received, like a browser without scripts.
It fills in the visible fields of a form, submits them with the hidden ones to the action of the form, and follows the redirect, or it opens a link to another list or page.
The flows know no route, query, or hidden field, so they fail if a page and the route of its form or link disagree.
-}
module FlowTests (flowTests) where

import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Eselsohr.Article (ArticleState (..), setReadState)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Store.Runtime (CollectionHost)
import Eselsohr.Web.Server (application)
import Markup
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
            links read' @?= []
            unread <- follow host "All (1)" read' >>= submit host "Mark as unread" []
            map formButton (forms unread) @?= map formButton (forms added)

            deleted <- submit host "Delete" [] unread
            links deleted @?= []
            map formButton (forms deleted) @?= ["Add"]
        , testCase "a contributor adds an article, and a holder who can’t see it deletes it" . withCollections $ \_ host -> do
            owner <- newCollection host
            contributor <- addGrant owner 1 (Set.singleton AddArticles) (WholeCollection (collectionIdentifier owner)) later
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Target" "https://example.com/target" (day 0)
            holder <- addGrant owner 2 (Set.singleton DeleteArticles) (OneArticle (collectionIdentifier owner) target) later

            receipt <- open host ("/b/" <> contributor) >>= submit host "Add" [("url", "https://example.com/new"), ("title", "New")]
            (links receipt, map formButton (forms receipt)) @?= ([], ["Add"])
            notice <- open host ("/b/" <> holder) >>= submit host "Delete" []
            assertBool "no deletion notice" (any (("The article was deleted." `Text.isInfixOf`) . content) notice)
            remaining <- open host ("/b/" <> ownerToken owner)
            links remaining @?= [("https://example.com/new", "New")]
        , testCase "a reader goes through all pages of a collection and back" . withCollections $ \_ host -> do
            owner <- newCollection host
            reader <- addGrant owner 1 (Set.singleton ReadArticles) (WholeCollection (collectionIdentifier owner)) later
            addArticles owner [setReadState (if even number then Read else Unread) (numberedArticle number) | number <- [1 .. 120]]
            let titles numbers = ["Article " <> Text.show number | number <- numbers :: [Int]]

            unread <- open host ("/b/" <> reader) >>= pagesToward host "Older"
            map (map snd . links) unread @?= [titles [119, 117 .. 21], titles [19, 17 .. 1]]
            everything <- follow host "All (120)" (last unread) >>= pagesToward host "Older"
            map (map snd . links) everything @?= [titles [120, 119 .. 71], titles [70, 69 .. 21], titles [20, 19 .. 1]]
            back <- pagesToward host "Newer" (last everything)
            back @?= reverse everything
        ]

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

-- | The page at a path of the application.
open :: CollectionHost -> Text -> IO [Node]
open host path = do
    page <- runApplication (application ignoreMessages host) (requestFor path defaultRequest)
    exchangeStatus page @?= 200
    pure (parsePage (exchangeBody page))

-- | Open the link to another list or page that has this text.
follow :: CollectionHost -> Text -> [Node] -> IO [Node]
follow host text page = case [address | (address, shown) <- navigation page, shown == text] of
    [address] -> open host address
    found -> assertFailure ("found " <> show (length found) <> " links to " <> show text)

-- | This page and all that follow when a holder opens the link with this text until a page has none, which may take ten steps.
pagesToward :: CollectionHost -> Text -> [Node] -> IO [[Node]]
pagesToward host text = go (10 :: Int)
  where
    go steps page
        | text `notElem` map snd (navigation page) = pure [page]
        | steps == 0 = assertFailure ("the link " <> show text <> " never ends")
        | otherwise = (page :) <$> (follow host text page >>= go (steps - 1))

-- | Fill in the only form of the page with this button, submit it, and open the page that the redirect names.
submit :: CollectionHost -> Text -> [(ByteString, Text)] -> [Node] -> IO [Node]
submit host button typed page = do
    form <- case filter ((== button) . formButton) (forms page) of
        [form] -> pure form
        found -> assertFailure ("found " <> show (length found) <> " forms with the button " <> show button)
    formMethod form @?= "post"
    assertBool "the form lacks a field" (all ((`elem` map fst (formFields form)) . fst) typed)

    let fields = [(name, encodeUtf8 (fromMaybe shown (lookup name typed))) | (name, shown) <- formFields form]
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

forms :: [Node] -> [Form]
forms page =
    [ Form (value "method" form) (value "action" form) [(encodeUtf8 name, value "value" input) | input <- elements ["input"] [form], Just name <- [attribute "name" input]] (Text.concat (map content (elements ["button"] [form])))
    | form <- elements ["form"] page
    ]

-- | The address and the text of the link to each article.
links :: [Node] -> [(Text, Text)]
links = addresses . elements ["li"]

-- | The address and the text of each link to another list or page.
navigation :: [Node] -> [(Text, Text)]
navigation = addresses . elements ["nav"]

addresses :: [Node] -> [(Text, Text)]
addresses nodes = [(value "href" link, content link) | link <- elements ["a"] nodes]

-- | The value of an attribute, or empty text if it is missing.
value :: Text -> Node -> Text
value name = fromMaybe "" . attribute name
