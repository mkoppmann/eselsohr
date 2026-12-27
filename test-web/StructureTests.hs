{- |
Module      : StructureTests
Description : Tests of the structure of the bearer page

The tests render the pure page, read it as a tree with "Markup", and compare it with tables.
On a page without lists, the view must change nothing.

The rules for references, labels, titles, and tags are checked on every page of 'overEveryPage', which combines the permissions that show something, both scopes, each submission, both lists, a list with a tag and a searched text, and a collection with and without articles.
-}
module StructureTests (structureTests) where

import Assertions (valid)
import Control.Monad (forM_)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.List (subsequences, (\\))
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (Article (..), ArticleState (..), mkTitle, newArticle, parseTags, renderTag, renderTitle, retag, setReadState, tagList)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Id (parseArticleId, renderArticleId)
import Eselsohr.Listing (Filter (..), Limits (..), View (..), mkSearchText, noLimits, unlimited)
import Eselsohr.Store (DescribedGrant (..), GrantSummary (..), Revised (..), Revision (..))
import Eselsohr.Web.BearerPage (Occasion (..), Readable (..), renderBearerPage)
import Eselsohr.Web.Form (AddField (..), AddInput (..), AddProblem (..), EditField (..), EditInput (..), EditProblem (..), LinkProblem (..), RejectedEdit (..), TitleRule (..))
import Eselsohr.Web.View (Notice (..))
import Eselsohr.WebUrl (parseWebUrl, renderWebUrl)
import ListingModel (listingOf)
import Markup
import RenderedPages
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, testCase, (@?=))
import WebFixtures

structureTests :: TestTree
structureTests =
    testGroup
        "Structure of the bearer page"
        [ testCase "each grant sees its forms, folded or not" $
            forM_ grantTable $ \(permissions, scope, articles, expected) -> do
                let page = render permissions scope plainPage firstPage articles
                    forms = [(Text.takeWhile (`notElem` ['?', '#']) (Text.takeWhileEnd (/= '/') action), [snd (foldLabel page fold) | fold@(Element "details" _ _) <- around]) | (form, around) <- elementsIn ["form"] page, Just action <- [attribute "action" form]]
                assertEqual (show (permissions, scope, length articles)) expected forms
                openFolds page @?= []
        , testCase "a rejected submission opens its fold, and its field refers to the message" $
            forM_ submissions $ \(name, occasion, folds, fields) -> do
                let page = render [minBound .. maxBound] whole occasion firstPage [first', second']
                    messages input = [Text.take 12 (content message) | message <- described page input, attribute "class" message == Just "error"]
                assertEqual name folds (openFolds page)
                [message | (message, around) <- elementsIn ["p", "div"] page, attribute "class" message == Just "error", fold@(Element "details" _ _) <- around, isNothing (attribute "open" fold)] @?= []
                assertEqual name fields [(field, isJust (attribute "aria-invalid" input), message) | input <- elements ["input"] page, Just field <- [attribute "name" input], message <- messages input]
        , testCase "the add form requires a title, or says next to an optional one what happens without it" $
            forM_ ((,) <$> [TitleRequired, TitleOptional] <*> [Visited [], AdditionRejected (AddInput "" "") (InvalidEntries [TitleEntry])]) $ \occasion@(rule, _) -> do
                let page = render [AddArticles] whole occasion firstPage []
                [(attribute "name" input, isJust (attribute "required" input), hinted page input) | input <- elements ["input"] page]
                    @?= [(Just "url", True, False), (Just "title", rule == TitleRequired, rule == TitleOptional)]
        , testCase "the field for the URL refers to the number of additions left, and the form is gone without any" $
            forM_ ((,) <$> [[AddArticles], [ReadArticles, AddArticles]] <*> [(Nothing, [[]], []), (Just 3, [["This link can add at most 3 more articles."]], ["This link can add at most 3 more articles."]), (Just 0, [], ["This link can’t add any more articles."])]) $ \(permissions, (remaining, descriptions, sentences)) -> do
                let grant = (summaryOf (Set.fromList permissions) whole Nothing){summaryAdditionsLeft = remaining}
                    page = parsePage (renderedPage plainPage firstPage grant [Revised first' (Revision 3)])
                [map content (described page input) | input <- elements ["input"] page, attribute "name" input == Just "url"] @?= descriptions
                [content text | text <- elements ["p"] page, "This link" `Text.isPrefixOf` content text] @?= sentences
        , testCase "the title of the page starts with a problem, but not after an addition that was applied" $
            forM_ ((,) <$> submissions <*> [(whole, "Unread articles", "Collection"), (one, "Article", "Article")]) $ \((name, occasion, _, _), (scope, title, heading)) -> do
                let page = render [ReadArticles] scope occasion firstPage [first']
                    problem = if name `elem` ["none", "optional title", "applied addition"] then "" else "Not saved: "
                assertEqual name [problem <> title <> " - Eselsohr"] (map content (elements ["title"] page))
                map content (elements ["h1"] page) @?= [heading]
        , testCase "a listed article names its state, its host, and its day" $ do
            let page = render [ReadArticles] whole plainPage (unlimited Everything 1) [first', setReadState Read second']
            map content (elements ["p"] page) @?= ["Unread, first.example, added 2026-01-03", "Tags: <i>economy</i>, \x2069\x202e trains", "Read, second.example, added 2026-01-02"]
            map (attribute "class") (elements ["li"] page) @?= [Just "unread", Nothing]
        , testCase "a tag shares an element with the comma behind it, and a space outside of this element separates it from the next one" $ do
            let line names = [children | Element "p" [("class", "quiet tags")] children <- elements ["p"] (render [ReadArticles] whole plainPage firstPage [retag (valid (parseTags names)) second'])]
                tag name = Element "bdi" [("lang", "")] [Content name]
                before name = Element "span" [] [tag name, Content ","]
            line "" @?= []
            line "a" @?= [[Content "Tags: ", tag "a"]]
            line "c, a, b" @?= [[Content "Tags: ", before "a", Content " ", before "b", Content " ", tag "c"]]
        , testCase "a reader of the collection sees both lists with their sizes, and the neighbors of a page" $
            forM_ listTable $ \(articles, view, title, lists, pages) -> do
                let page = render [ReadArticles] whole plainPage view articles
                    links nav = [(content link, attribute "href" link, isJust (attribute "aria-current" link)) | link <- elements ["a"] [nav]]
                    navigation = elements ["nav"] page
                assertEqual (show (length articles, view)) [title <> " - Eselsohr"] (map content (elements ["title"] page))
                [(name, relation) | link <- elements ["a"] navigation, Just relation <- [attribute "rel" link], name <- [content link], (name, relation) `notElem` [("Newer", "prev"), ("Older", "next")]] @?= []
                [(attribute "aria-label" nav, links nav, map content (elements ["span"] [nav])) | nav <- navigation]
                    @?= (Just "Lists", lists, []) : [(Just "Pages", [(name, Just address, False) | (name, address) <- neighbors], [number]) | Just (number, neighbors) <- [pages]]
        , testCase "each form returns to the list and page, at its article or the neighbor of one that leaves the list" $
            forM_ returnTable $ \(articles, view, number, addition, others) -> do
                let page = render [minBound .. maxBound] whole plainPage view articles
                    place = maybe "" (("#" <>) . anchorOf . articleId . numberedArticle)
                    actions nodes = [action | form <- elements ["form"] nodes, Just action <- [attribute "action" form]]
                    item = [listed | listed <- elements ["li"] page, attribute "id" listed == Just (anchorOf (articleId (numberedArticle number)))]
                assertEqual (show (length articles, view, number)) ["/b/token/" <> verb <> query <> place target | (verb, query, target) <- others] (actions item)
                take 1 (actions page) @?= ["/b/token/add" <> addition]
        , testCase "an empty list says whether the collection is empty too" $ do
            let texts articles = map content (elements ["p"] (render [ReadArticles] whole plainPage firstPage articles))
            texts [] @?= ["No articles yet."]
            texts [setReadState Read first'] @?= ["No unread articles."]
        , testCase "a reader of the collection searches for a text and chooses one of the tags in use, and can clear both" $ do
            let chosen view articles = do
                    let page = render [ReadArticles] whole plainPage view articles
                    ( [(attribute "role" found, attribute "method" found, attribute "action" found, attribute "autocomplete" found, [(attribute "name" field, attribute "value" field) | field <- elements ["input"] [found]]) | found <- elements ["form"] page]
                        , [(attribute "value" option, content option, isJust (attribute "selected" option)) | option <- elements ["option"] page]
                        , [(content message, map (attribute "href") (elements ["a"] [message])) | message <- elements ["div"] page, attribute "class" message == Just "notice"]
                        , map content (elements ["p"] page) \\ ["Unread, second.example, added 2026-01-02"]
                        )
                form fields text = [(Just "search", Just "get", Just "/b/token", Just "off", [(Just name, Just "") | name <- fields] <> [(Just "search", Just text)])]
                tagged name = retag (valid (parseTags name)) second'
                anyTag = (Just "", "Any", False)
                a = (Nothing, "a", False)
                notice limits = ("Only articles " <> limits <> " are listed. Clear the search", [Just "/b/token"])
                noticeForAll limits = ("Only articles " <> limits <> " are listed. Clear the search", [Just "/b/token?all"])
                both text name = (search text){limitTag = limitTag (only name)}
            chosen (unlimited OnlyUnread 1) [] @?= ([], [], [], ["No articles yet."])
            chosen (unlimited OnlyUnread 1) [second'] @?= (form [] "", [], [], [])
            chosen (unlimited Everything 1) [setReadState Read (tagged "b, a")] @?= (form ["all"] "", [anyTag, a, (Nothing, "b", False)], [], ["Read, second.example, added 2026-01-02", "Tags: a, b"])

            chosen (View OnlyUnread (only "b") 1) [tagged "a, b"] @?= (form [] "", [anyTag, a, (Nothing, "b", True)], [notice "with the tag b"], ["Tags: a, b"])
            chosen (View OnlyUnread (search "SCRIPT") 1) [tagged "a"] @?= (form [] "SCRIPT", [anyTag, a], [notice "with “SCRIPT” in their title or URL"], ["Tags: a"])
            chosen (View Everything (both "second" "a") 1) [tagged "a"] @?= (form ["all"] "second", [anyTag, (Nothing, "a", True)], [noticeForAll "with the tag a and with “second” in their title or URL"], ["Tags: a"])

            chosen (View OnlyUnread (only "b") 1) [setReadState Read (tagged "b")] @?= (form [] "", [anyTag, (Nothing, "b", True)], [notice "with the tag b"], ["No unread articles match your search."])
            chosen (View OnlyUnread (search "a missing text") 1) [second'] @?= (form [] "a missing text", [], [notice "with “a missing text” in their title or URL"], ["No articles match your search."])
            chosen (View Everything (both "<i>" "<b>") 3) [tagged "a"] @?= (form ["all"] "<i>", [anyTag, (Nothing, "<b>", True), a], [noticeForAll "with the tag <b> and with “<i>” in their title or URL"], ["No articles match your search."])
            chosen (View Everything (only "b") 1) [] @?= (form ["all"] "", [anyTag, (Nothing, "b", True)], [noticeForAll "with the tag b"], ["No articles yet."])
        , testCase "a view changes nothing on the page of any other holder" $
            forM_ [(permissions, scope) | permissions <- subsequences [minBound .. maxBound], scope <- [whole, one], scope == one || ReadArticles `notElem` permissions] $ \(permissions, scope) -> do
                let page view = render permissions scope plainPage view [setReadState Read first']
                forM_ [unlimited Everything 2, View OnlyUnread (only "economy") 1, View OnlyUnread (search "first") 1] $ \view -> page view @?= page (unlimited OnlyUnread 1)
                elements ["nav"] (page (unlimited Everything 2)) @?= []
                [address | element <- allElements (page (unlimited Everything 2)), name <- ["href", "action"], Just address <- [attribute name element], Text.any (`elem` ['?', '#']) address] @?= []
        , testCase "a message about a stored URL names its article and links to its place among all articles" $
            forM_ [(3, "/b/token?all&page=2"), (9, "/b/token?all&page=2"), (60, "/b/token?all")] $ \(number, address) -> do
                let stored = numberedArticle number
                    input = AddInput (" " <> renderWebUrl (articleUrl stored)) "Submitted"
                    -- Among the unread articles, number 9 is on the first page.
                    articles = [setReadState (if number' `elem` [3, 10 .. 59] then Read else Unread) (numberedArticle number') | number' <- [1 .. 60]]
                    page = render [ReadArticles, AddArticles] whole (TitleRequired, AdditionRejected input StoredUrl) firstPage articles
                [(attribute "href" link, content link) | (link, around) <- elementsIn ["a"] page, message@(Element "div" _ _) <- around, attribute "class" message == Just "error"]
                    @?= [(Just (address <> "#" <> anchorOf (articleId stored)), titleOf stored)]
        , testCase "a rejected title appears at its article, and a rejected read state at the top with a link to it" $
            forM_ ((,) <$> [(Unread, 60, "Unread articles, page 1 of 2", ""), (Unread, 3, "Unread articles, page 2 of 2", "?page=2"), (Read, 3, "All articles, page 2 of 2", "?all&page=2")] <*> [False, True]) $ \((state, number, title, query), onlyState) -> do
                let edited = articleId (numberedArticle number)
                    articles = [if articleId article == edited then setReadState state article else article | article <- map numberedArticle [1 .. 60]]
                    rejected = if onlyState then StaleState edited else RejectedInput (EditInput edited (Revision 1) (NonEmpty.singleton (TitleField, "Submitted"))) StaleInput
                    page = render [ReadArticles, ChangeTitles, ChangeReadState] whole (TitleRequired, EditRejected rejected) firstPage articles
                    messages = [(message, [attribute "id" item | item@(Element "li" _ _) <- around]) | (message, around) <- elementsIn ["p", "div"] page, attribute "class" message == Just "error"]
                    targets = [identifier | item <- elements ["li"] page, Just identifier <- [attribute "id" item]]
                map content (elements ["title"] page) @?= ["Not saved: " <> title <> " - Eselsohr"]
                if onlyState
                    then (map snd messages, [address | link <- elements ["a"] (map fst messages), Just address <- [attribute "href" link]], targets) @?= ([[]], ["/b/token" <> query <> "#" <> anchorOf edited], [])
                    else (map snd messages, length targets) @?= ([[Just (anchorOf edited)]], length (elements ["li"] page))
                [content message | message <- elements ["p"] page, "no longer exists" `Text.isInfixOf` content message] @?= []
        , testCase "the message about a rejected read state is the first element after the heading, and has a link only on a page with lists" $
            forM_ [(whole, first', "The article bel", ["/b/token#" <> anchorOf (articleId first')]), (one, first', "The article bel", []), (whole, second', "The article you", [])] $ \(scope, edited, start, links) -> do
                let page = render [ReadArticles, AddArticles, ChangeReadState] scope (TitleRequired, EditRejected (StaleState (articleId edited))) firstPage [first']
                    found = take 1 (drop 1 (dropWhile (`notElem` elements ["h1"] page) (allElements page)))
                [(attribute "class" message, Text.take 15 (content message)) | message <- found] @?= [(Just "error", start)]
                mapMaybe (attribute "href") (elements ["a"] found) @?= links
        , testCase "a page of 50 articles with two tags, and titles and URLs of 60 characters, stays small, also if a tag and a text limit the list" . forM_ [(noLimits, 100000), (only "economics", 104000), ((search "word words"){limitTag = limitTag (only "economics")}, 108000)] $ \(limits, most) -> do
            let url = Text.justifyLeft 60 'x' "https://magazine.example.org/"
                articles = [article{articleTitle = valid (mkTitle (Text.replicate 11 "Word " <> "Words")), articleUrl = valid (parseWebUrl url), articleTags = valid (parseTags ("economics, public transport " <> Text.show (number `mod` 50)))} | number <- [1 .. 150], let article = numberedArticle number]
                listing = listingOf revisedValue (map (`Revised` Revision 3) articles) (View Everything limits 2) Nothing
                bearer = Text.justifyLeft 69 'x' "v2."
                size = LazyByteString.length (uncurry (renderBearerPage bearer) plainPage (DescribedGrant (day 0) (summaryOf (Set.fromList [minBound .. maxBound]) whole Nothing)) (ReadableCollection listing))
            assertBool (show size <> " bytes") (size < most)
        , testCase "a holder who may issue links finds a button at each article of a list, which belongs to the form with the view" $ do
            let page = render [ReadArticles, Delegate] whole plainPage (unlimited Everything 2) (map numberedArticle [1 .. 60])
                buttons = [(attribute "form" button, attribute "name" button, attribute "value" button, attribute "id" item) | (button, around) <- elementsIn ["button"] page, item@(Element "li" _ _) <- around]
            [(attribute "id" form, [(attribute "name" field, attribute "value" field) | field <- elements ["input"] [form]], map content (elements ["button"] [form])) | form <- elements ["form"] page]
                @?= [(Just "share", [(Just "all", Just ""), (Just "page", Just "2")], ["Share this collection"]), (Nothing, [(Just "all", Just ""), (Just "search", Just "")], ["Search"])]
            buttons @?= [(Just "share", Just "article", Just (renderArticleId (articleId shared)), Just (anchorOf (articleId shared))) | number <- [10, 9 .. 1], let shared = numberedArticle number]
            [content button | button <- elements ["button"] (render [ReadArticles, Delegate] one plainPage firstPage [first'])] @?= ["Share this article"]
        , testCase "a deletion form has a required confirmation, which the browser doesn’t send" $
            forM_ [([ReadArticles, DeleteArticles], [first']), ([DeleteArticles], [])] $ \(permissions, articles) -> do
                let fields = filter isShown (elements ["input"] (render permissions one plainPage firstPage articles))
                [(attribute "type" field, attribute "required" field, attribute "name" field) | field <- fields] @?= [(Just "checkbox", Just "", Nothing)]
        , testCase "every identifier is unique, every reference has a target, and every field has a label" . overEveryPage $ \_ page -> disconnected page @?= []
        , testCase "every control in the list refers to the title of its article" . overEveryPage $ \articles page -> do
            let items = elements ["li"] page
            [map content (elements ["h2"] [item]) | item <- items] @?= [[titleOf article] | article <- articles]
            forM_ (zip articles items) $ \(article, item) ->
                [control | control <- elements ["input", "button", "summary"] [item], isShown control, titleOf article `notElem` map content (described page control)] @?= []
        , testCase "the page of an article learns neither the address nor the window that opened it" . overEveryPage $ \articles page ->
            externalLinks page @?= [(renderWebUrl (articleUrl article), Just "noreferrer") | article <- articles]
        , testCase "a title stays text, of unknown language and direction, and in a block of its own" . overEveryPage $ \articles page -> do
            let showing = [found | found@(element, _) <- withAncestors page, any ((`elem` ownText element) . titleOf) articles]
            assertBool "a title is missing" (length showing >= length articles)
            [element | (element, _) <- showing, (attribute "lang" element, attribute "dir" element) /= (Just "", Just "auto")] @?= []
            [element | (element@(Element "a" _ _), around) <- showing, content element `notElem` [content block | block@(Element name _ _) <- around, name `elem` ["h2", "p"]]] @?= []
            [name | (Element name _ _, _) <- showing, name `notElem` ["a", "input"]] @?= []
        , testCase "only a URL and a title without the hint are required, and titles, tags, the searched text, and the submission to a used-up link are of unknown language" . overEveryPage $ \_ page -> do
            let fields = [(attribute "name" field, isJust (attribute "required" field), hinted page field, attribute "lang" field) | field <- elements ["input"] page, isShown field, attribute "type" field /= Just "checkbox"]
            filter (`notElem` [(Just "url", True, False, Nothing), (Just "title", True, False, Just ""), (Just "title", False, True, Just ""), (Just "tags", False, False, Just ""), (Just "search", False, False, Just ""), (Nothing, False, False, Just "")]) fields @?= []
            filter (/= (Just "", [("Any", "en")])) [(attribute "lang" list, [(content option, language) | option <- elements ["option"] [list], Just language <- [attribute "lang" option]]) | list <- elements ["select"] page] @?= []
        , testCase "every reader sees the tags of an article and what limits the list, each as text of unknown language in an element of its own" . overEveryPage $ \articles page -> do
            let shown nodes = [(content tag, attribute "lang" tag) | tag <- elements ["bdi"] nodes]
                notices = [notice | notice <- elements ["div"] page, attribute "class" notice == Just "notice"]
            [shown [item] | item <- elements ["li"] page] @?= [[(renderTag tag, Just "") | tag <- tagList (articleTags article)] | article <- articles]
            length (shown page) @?= sum (map (length . tagList . articleTags) articles) + length (shown notices)
            length (shown notices) @?= 2 * length notices
            filter ((/= Just "") . snd) (shown notices) @?= []
        ]

------------------------------------------------------------------------
-- Pages
------------------------------------------------------------------------

grantTable :: [([Permission], Scope, [Article], [(Text, [Text])])]
grantTable =
    [ ([minBound .. maxBound], whole, [first'], [folded "Add an article" "add", visible "link", searching, visible "state", folded "Edit" "edit", folded "Edit" "delete"])
    , ([minBound .. maxBound], whole, [setReadState Read first'], [folded "Add an article" "add", visible "link", searching])
    , ([minBound .. maxBound], whole, [second'], [folded "Add an article" "add", visible "link", searching, visible "state", folded "Edit" "edit", folded "Edit" "delete"])
    , ([minBound .. maxBound], whole, [], [visible "add", visible "link"])
    , ([minBound .. maxBound], one, [first'], [visible "link", visible "state", folded "Edit" "edit", folded "Edit" "delete"])
    , ([minBound .. maxBound], one, [setReadState Read first'], [visible "link", visible "state", folded "Edit" "edit", folded "Edit" "delete"])
    , (filter (/= ReadArticles) [minBound .. maxBound], whole, [], [visible "add", visible "link"])
    , (filter (/= ReadArticles) [minBound .. maxBound], one, [], [visible "link", visible "delete"])
    , ([ReadArticles, Delegate], whole, [first'], [visible "link", searching])
    , ([Delegate], whole, [], [])
    , ([ReadArticles, AddArticles], whole, [first'], [folded "Add an article" "add", searching])
    , ([ReadArticles, AddArticles], one, [first'], [])
    , ([ReadArticles, ChangeTitles], whole, [first'], [searching, folded "Edit" "edit"])
    , ([ReadArticles, ChangeTags], whole, [first'], [searching, folded "Edit" "edit"])
    , ([ReadArticles, ChangeTags, DeleteArticles], one, [first'], [folded "Edit" "edit", folded "Edit" "delete"])
    , ([ReadArticles, ChangeReadState], whole, [first'], [searching, visible "state"])
    , ([ReadArticles, DeleteArticles], whole, [first'], [searching, folded "Delete" "delete"])
    , ([ReadArticles, DeleteArticles], one, [first'], [folded "Delete" "delete"])
    , ([ReadArticles], whole, [first'], [searching])
    , ([ReadArticles], one, [first'], [])
    , ([DeleteArticles], whole, [], [])
    , ([], whole, [], [])
    ]
  where
    -- The search returns to the page itself.
    searching = visible "token"
    visible action = (action, [])
    folded name action = (action, [name])

{- | The articles of a collection and a view of them, with the title of the page, the links to both lists, and the page number with its neighbors.
A link to a list has its address and whether it is marked as the current one.
-}
listTable :: [([Article], View, Text, [(Text, Maybe Text, Bool)], Maybe (Text, [(Text, Text)]))]
listTable =
    [ ([], unlimited OnlyUnread 1, "Unread articles", lists True 0 0, Nothing)
    , ([setReadState Read first', second'], unlimited OnlyUnread 1, "Unread articles", lists True 1 2, Nothing)
    , ([setReadState Read first', second'], unlimited Everything 1, "All articles", lists False 1 2, Nothing)
    , (long, unlimited OnlyUnread 1, "Unread articles", lists True 50 120, Nothing)
    , (long, unlimited Everything 1, "All articles, page 1 of 3", lists False 50 120, Just ("Page 1 of 3", [("Older", "/b/token?all&page=2")]))
    , (long, unlimited Everything 2, "All articles, page 2 of 3", lists False 50 120, Just ("Page 2 of 3", [("Newer", "/b/token?all"), ("Older", "/b/token?all&page=3")]))
    , (long, unlimited Everything 9, "All articles, page 3 of 3", lists False 50 120, Just ("Page 3 of 3", [("Newer", "/b/token?all&page=2")]))
    , (take 51 long, unlimited OnlyUnread 2, "Unread articles", lists True 50 51, Nothing)
    , (map (setReadState Unread) long, unlimited OnlyUnread 2, "Unread articles, page 2 of 3", lists True 120 120, Just ("Page 2 of 3", [("Newer", "/b/token"), ("Older", "/b/token?page=3")]))
    , (second' : map withTag long, View Everything tag 2, "All articles, page 2 of 3, tag long reads", listsOf "tag=long%20reads" False 50 120, Just ("Page 2 of 3", [("Newer", "/b/token?all&tag=long%20reads"), ("Older", "/b/token?all&tag=long%20reads&page=3")]))
    , ([first'], View OnlyUnread tag 1, "Unread articles, tag long reads", listsOf "tag=long%20reads" True 0 0, Nothing)
    , (second' : map withTag long, View Everything (search "ARTICLE  1"){limitTag = limitTag tag} 2, "All articles, search ARTICLE 1, tag long reads", listsOf "tag=long%20reads&search=ARTICLE%201" False 11 32, Nothing)
    , (first' : long, View OnlyUnread (search "article") 1, "Unread articles, search article", listsOf "search=article" True 50 120, Nothing)
    ]
  where
    lists = listsOf ""
    listsOf :: Text -> Bool -> Int -> Int -> [(Text, Maybe Text, Bool)]
    listsOf limit unread few many = [("Unread (" <> Text.show few <> ")", Just ("/b/token" <> query [limit]), unread), ("All (" <> Text.show many <> ")", Just ("/b/token" <> query ["all", limit]), not unread)]
    query names = case filter (not . Text.null) names of
        [] -> ""
        parameters -> "?" <> Text.intercalate "&" parameters
    tag = only "long reads"
    withTag = retag (valid (parseTags "long reads"))
    long = [setReadState (if number > 50 then Read else Unread) (numberedArticle number) | number <- [1 .. 120]]

{- | The articles of a collection, a view of them, and the number of a listed one, with what follows the path in the action of the add form, and the forms of this article.
Each of these forms has its verb, its query, and the number of the article in its fragment.
-}
returnTable :: [([Article], View, Int, Text, [(Text, Text, Maybe Int)])]
returnTable =
    [ (unread, unlimited OnlyUnread 1, 120, "", returns "" 119 120 119)
    , (unread, unlimited OnlyUnread 1, 71, "", returns "" 70 71 70)
    , (unread, unlimited OnlyUnread 2, 70, "?page=2", returns "?page=2" 69 70 69)
    , (unread, unlimited OnlyUnread 9, 1, "?page=3", returns "?page=3" 2 1 2)
    , (unread, unlimited Everything 1, 100, "?all", returns "?all" 100 100 99)
    , (unread, unlimited Everything 2, 21, "?all&page=2", returns "?all&page=2" 21 21 20)
    , (take 101 unread, unlimited Everything 3, 1, "?all&page=3", returns "?all&page=3" 1 1 2)
    , (concat [[numberedArticle number, tagged (number + 1)] | number <- [1, 3 .. 119]], View OnlyUnread (only "haskell") 2, 10, "?tag=haskell&page=2", returns "?tag=haskell&page=2" 8 10 8)
    , ([numberedArticle 1], unlimited OnlyUnread 1, 1, "", [("state", "", Nothing), ("edit", "", Just 1), ("delete", "", Nothing)])
    , (map (\number -> setReadState (if number == 2 then Read else Unread) (numberedArticle number)) [1 .. 3], unlimited OnlyUnread 1, 3, "", returns "" 1 3 1)
    ]
  where
    unread = map numberedArticle [1 .. 120]
    tagged = retag (valid (parseTags "haskell")) . numberedArticle
    returns query state edited deletion = [("state", query, Just state), ("edit", query, Just edited), ("delete", query, Just deletion)]

{- | What a submission led to, the folds that it opens, and the fields that refer to a message.
A fold has the titles that its label refers to, and a field whether it is marked as invalid and the start of the message.
-}
submissions :: [(String, (TitleRule, Occasion), [([Text], Text)], [(Text, Bool, Text)])]
submissions =
    [ ("none", plainPage, [], [])
    , ("optional title", (TitleOptional, Visited []), [], [])
    , ("applied addition", (TitleRequired, Visited [ArticleSubmitted]), [], [])
    , ("invalid URL", addition (InvalidEntries [UrlEntry]), [add], [("url", True, "The URL must")])
    , ("invalid addition", addition (InvalidEntries [UrlEntry, TitleEntry]), [add], [("url", True, "The URL must"), ("title", True, "The title mu")])
    , ("invalid optional title", (TitleOptional, snd (addition (InvalidEntries [TitleEntry]))), [add], [("title", True, "The title ca")])
    , ("stored URL", (TitleRequired, AdditionRejected (AddInput "https://second.example/b" "Submitted") StoredUrl), [add], [("url", True, "This collect")])
    , ("full collection", addition FullCollection, [add], [])
    , ("used-up link", addition UsedUpLink, [], [])
    , ("invalid title", edit (InvalidFields [TitleField]), [second], [("title", True, "The title mu")])
    , ("invalid tags", edit (InvalidFields [TagsField]), [second], [("tags", True, "Separate the")])
    , ("invalid title and tags", edit (InvalidFields [TitleField, TagsField]), [second], [("title", True, "The title mu"), ("tags", True, "Separate the")])
    , ("stale edit", edit StaleInput, [second], [("title", False, "This article"), ("tags", False, "This article")])
    , ("stale state", (TitleRequired, EditRejected (StaleState (articleId second'))), [], [])
    , ("missing article", (TitleRequired, EditRejected (StaleState (valid (parseArticleId "123e4567-e89b-42d3-a456-426614174009")))), [], [])
    , ("no link", (TitleRequired, NoLinkCreated NoPlaceForLink), [], [])
    ]
  where
    addition problem = (TitleRequired, AdditionRejected (AddInput "https://submitted.example/" "Submitted") problem)
    edit problem = (TitleRequired, EditRejected (RejectedInput (EditInput (articleId second') (Revision 1) ((TitleField, "Submitted") :| [(TagsField, "tag")])) problem))
    add = ([], "Add an article")
    second = ([titleOf second'], "Edit")

overEveryPage :: ([Article] -> [Node] -> Assertion) -> Assertion
overEveryPage check =
    forM_ [(permissions, listed, occasion) | permissions <- subsequences [ReadArticles, ChangeTitles, ChangeTags, ChangeReadState, DeleteArticles, AddArticles, Delegate], listed <- lists, (_, occasion, _, _) <- submissions] $ \(permissions, (scope, view, articles), occasion) ->
        check (if ReadArticles `elem` permissions then articles else []) (render permissions scope occasion view articles)
  where
    -- The title of the first article contains it.
    hostile = valid (mkSearchText "First</b> &amp; \x2069\x202e")
    lists = [(whole, firstPage, [first', second']), (whole, unlimited Everything 1, [first', setReadState Read second']), (whole, View OnlyUnread (Limits (listToMaybe (tagList (articleTags first'))) (Just hostile)) 1, [first']), (whole, firstPage, []), (one, firstPage, [first'])]

render :: [Permission] -> Scope -> (TitleRule, Occasion) -> View -> [Article] -> [Node]
render permissions scope occasion view = parsePage . renderedPage occasion view grant . map (`Revised` Revision 3)
  where
    -- Only a used-up link has this problem.
    grant = (summaryOf (Set.fromList permissions) scope Nothing){summaryAdditionsLeft = case snd occasion of AdditionRejected _ UsedUpLink -> Just 0; _ -> Nothing}

firstPage :: View
firstPage = unlimited OnlyUnread 1

whole, one :: Scope
whole = WholeCollection
one = OneArticle (articleId first')

-- | Two unread articles, the newer one first and with tags; their titles and tags contain markup and characters that reverse the text after them.
first', second' :: Article
first' = retag (valid (parseTags "<i>economy</i>, \x2069\x202e trains")) $ newArticle (valid (parseArticleId "123e4567-e89b-42d3-a456-426614174002")) (valid (mkTitle "<b>First</b> &amp; \x2069\x202e")) (valid (parseWebUrl "https://first.example/a")) (day 2)
second' = newArticle (valid (parseArticleId "123e4567-e89b-42d3-a456-426614174003")) (valid (mkTitle "\"><script>\x2069\x202e")) (valid (parseWebUrl "https://second.example/b")) (day 1)

hinted :: [Node] -> Node -> Bool
hinted page input = or [all (`Text.isInfixOf` content text) ["Leave this empty", "a few seconds", "the title is the URL"] | text <- described page input]

titleOf :: Article -> Text
titleOf = renderTitle . articleTitle

------------------------------------------------------------------------
-- Elements
------------------------------------------------------------------------

-- | The titles that the label of a fold refers to, and its text.
foldLabel :: [Node] -> Node -> ([Text], Text)
foldLabel page fold = (concatMap (map content . described page) summaries, Text.concat (map content summaries))
  where
    summaries = elements ["summary"] [fold]

openFolds :: [Node] -> [([Text], Text)]
openFolds page = [foldLabel page fold | fold <- elements ["details"] page, isJust (attribute "open" fold)]

-- | The text that an element shows itself, as its value or beside other elements.
ownText :: Node -> [Text]
ownText = \case
    Element _ attributes children -> [value | ("value", value) <- attributes] <> [text | Content text <- children]
    Content _ -> []
