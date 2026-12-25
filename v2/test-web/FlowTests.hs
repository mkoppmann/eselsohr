{- |
Module      : FlowTests
Description : Whole flows through the forms that the pages offer

Each flow starts at a bearer URL and takes every other request from the page it has received, like a browser without scripts.
It fills in the visible fields of a form, submits them with the hidden ones to the action of the form, and follows the redirect, or it opens a link to another list or page.
Like a browser, it keeps the fragment of the action, which a redirect lacks, and continues at the article that this fragment names.
The flows know no route, query, or hidden field, so they fail if a page and the route of its form or link disagree.
-}
module FlowTests (flowTests) where

import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe, listToMaybe)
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
        , testCase "the owner works through the second page of the unread list" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 120])
            start <- open host ("/b/" <> ownerToken owner) >>= follow host "Older"

            (first', afterFirst) <- listed "Article 50" start >>= submitAt host "Mark as read" []
            (first', shownPage afterFirst) @?= (Just "Article 49", ["Page 2 of 3"])
            (second', afterSecond) <- listed "Article 49" afterFirst >>= submitAt host "Mark as read" []
            (second', shownPage afterSecond) @?= (Just "Article 48", ["Page 2 of 3"])
            (renamed, afterTitle) <- listed "Article 48" afterSecond >>= submitAt host "Change title" [("title", "Renamed")]
            (renamed, shownPage afterTitle) @?= (Just "Renamed", ["Page 2 of 3"])
            (deleted, afterDeletion) <- listed "Renamed" afterTitle >>= submitAt host "Delete" []
            (deleted, shownPage afterDeletion) @?= (Just "Article 47", ["Page 2 of 3"])
            map snd (links afterDeletion) @?= ["Article " <> Text.show number | number <- [70, 69 .. 51] <> [47, 46 .. 18 :: Int]]

            (added, afterAddition) <- submitAt host "Add" [("url", "https://example.com/new"), ("title", "New")] afterDeletion
            (added, shownPage afterAddition, take 1 (links afterAddition)) @?= (Nothing, ["Page 1 of 3"], [("https://example.com/new", "New")])
        , testCase "a holder who deletes the last article of the last page continues on the page before it" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 101])
            start <- open host ("/b/" <> ownerToken owner) >>= follow host "All (101)" >>= fmap last . pagesToward host "Older"
            map snd (links start) @?= ["Article 1"]

            (deleted, page) <- submitAt host "Delete" [] start
            (deleted, shownPage page) @?= (Just "Article 2", ["Page 2 of 2"])
        , testCase "a title that is rejected because the article was read elsewhere is submitted again from the list of all articles" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 120])
            outdated <- open host ("/b/" <> ownerToken owner) >>= follow host "Older" >>= listed "Article 21"
            _ <- submit host "Mark as read" [] outdated

            (place, rejected) <- submitExpecting 409 host "Change title" [("title", "Submitted")] outdated
            (place, shownPage rejected) @?= (Just "Article 21", ["Page 2 of 3"])
            map content (elements ["title"] rejected) @?= ["Not saved: All articles, page 2 of 3 - Eselsohr"]
            (again, accepted) <- listed "Article 21" rejected >>= submitAt host "Change title" []
            (again, shownPage accepted) @?= (Just "Submitted", ["Page 2 of 3"])
            length (links accepted) @?= 50
        , testCase "a read state that is rejected names its article at the top, where a browser stays because the fragment has no target" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 120])
            outdated <- open host ("/b/" <> ownerToken owner) >>= follow host "Older" >>= listed "Article 22"
            _ <- submit host "Mark as read" [] outdated

            (place, rejected) <- submitExpecting 409 host "Mark as read" [] outdated
            (place, shownPage rejected) @?= (Nothing, ["Page 2 of 3"])
            address <- case addresses [message | message <- elements ["div"] rejected, attribute "class" message == Just "error"] of
                [(address, "Article 22")] -> pure address
                found -> assertFailure ("the message has the links " <> show found)
            opened <- open host address
            map content (elements ["title"] opened) @?= ["All articles, page 2 of 3 - Eselsohr"]
            targetOf address opened @?= Just "Article 22"
        , testCase "a read state of a deleted article leads to the notice at the top" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 3])
            outdated <- open host ("/b/" <> ownerToken owner) >>= listed "Article 2"
            _ <- submit host "Delete" [] outdated

            (place, rejected) <- submitExpecting 409 host "Mark as read" [] outdated
            (place, map snd (links rejected)) @?= (Nothing, ["Article 3", "Article 1"])
            [content message | message <- elements ["p"] rejected, attribute "class" message == Just "error"] @?= ["The article you edited no longer exists."]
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

-- | Fill in the only form of the page or article with this button, submit it, and open the page that the redirect names.
submit :: CollectionHost -> Text -> [(ByteString, Text)] -> [Node] -> IO [Node]
submit host button typed = fmap snd . submitAt host button typed

-- | Submit a form like 'submit', and also return the title of the article at which a browser continues.
submitAt :: CollectionHost -> Text -> [(ByteString, Text)] -> [Node] -> IO (Maybe Text, [Node])
submitAt = submitExpecting 303

-- | Submit a form and return the page of the response with this status, or the page to which it redirects.
submitExpecting :: Int -> CollectionHost -> Text -> [(ByteString, Text)] -> [Node] -> IO (Maybe Text, [Node])
submitExpecting status host button typed page = do
    form <- case filter ((== button) . formButton) (forms page) of
        [form] -> pure form
        found -> assertFailure ("found " <> show (length found) <> " forms with the button " <> show button)
    formMethod form @?= "post"
    assertBool "the form lacks a field" (all ((`elem` map fst (formFields form)) . fst) typed)

    let fields = [(name, encodeUtf8 (fromMaybe shown (lookup name typed))) | (name, shown) <- formFields form]
    request <- requestFor (formAction form) <$> formRequest "" "" (renderSimpleQuery False fields)
    response <- runApplication (application ignoreMessages host) request
    exchangeStatus response @?= status
    shown <- case lookup "Location" (exchangeHeaders response) of
        Just location -> open host (decodeUtf8 location)
        Nothing -> pure (parsePage (exchangeBody response))
    pure (targetOf (formAction form) shown, shown)

-- | The title of the article that the fragment of an address names on a page.
targetOf :: Text -> [Node] -> Maybe Text
targetOf address page = listToMaybe [Text.concat (map content (elements ["h2"] [item])) | item <- elements ["li"] page, attribute "id" item == Just place]
  where
    place = Text.drop 1 (Text.dropWhile (/= '#') address)

-- | Change the target of a request to an address, whose fragment a browser doesn’t send.
requestFor :: Text -> Request -> Request
requestFor address request = request{pathInfo = segments, queryString = query}
  where
    (segments, query) = decodePath (encodeUtf8 (Text.takeWhile (/= '#') address))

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

-- | The part of the page that shows the article with this title.
listed :: Text -> [Node] -> IO [Node]
listed title page = case [item | item <- elements ["li"] page, title `elem` map content (elements ["h2"] [item])] of
    [item] -> pure [item]
    found -> assertFailure ("found " <> show (length found) <> " articles with the title " <> show title)

-- | The number of the page, if its list has several.
shownPage :: [Node] -> [Text]
shownPage page = map content (elements ["span"] (elements ["nav"] page))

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
