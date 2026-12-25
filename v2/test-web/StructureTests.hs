{- |
Module      : StructureTests
Description : Tests of the structure of the bearer page

The tests render the pure page and read it as a tree with "Markup".
They compare the forms that each grant sees, the folds around them, and what a rejected submission changes with tables.

The rules for references, labels, and titles are checked on every page of 'overEveryPage', which combines the permissions that show something, both scopes, each submission, and a collection with and without articles.
-}
module StructureTests (structureTests) where

import Control.Monad (forM_)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.List (nub, subsequences)
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (Article (..), ArticleState (..), mkTitle, newArticle, renderTitle, setReadState)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Id (parseArticleId, parseCollectionId)
import Eselsohr.Store (GrantView (..), Revised (..), Revision (..))
import Eselsohr.Web.Form (AddInput (..), FieldProblem (..), RejectedEdit (..), TitleInput (..), TitleProblem (..))
import Eselsohr.Web.Page (PageExtras (..), plainPage, renderBearerPage)
import Eselsohr.WebUrl (parseWebUrl)
import Markup
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, testCase, (@?=))
import WebFixtures

structureTests :: TestTree
structureTests =
    testGroup
        "Structure of the bearer page"
        [ testCase "each grant sees its forms, folded or not" $
            forM_ grantTable $ \(permissions, scope, articles, expected) -> do
                let page = render permissions scope plainPage articles
                    forms = [(Text.takeWhileEnd (/= '/') action, [snd (foldLabel page fold) | fold@(Element "details" _ _) <- around]) | (form, around) <- elementsIn ["form"] page, Just action <- [attribute "action" form]]
                assertEqual (show (permissions, scope, length articles)) expected forms
                openFolds page @?= []
        , testCase "a rejected submission opens its fold, and its field refers to the message" $
            forM_ submissions $ \(name, extras, folds, fields) -> do
                let page = render [minBound .. maxBound] whole extras [first', second']
                    messages input = [Text.take 12 (content message) | message <- described page input, attribute "class" message == Just "error"]
                assertEqual name folds (openFolds page)
                [message | (message, around) <- elementsIn ["p"] page, attribute "class" message == Just "error", fold@(Element "details" _ _) <- around, isNothing (attribute "open" fold)] @?= []
                assertEqual name fields [(field, isJust (attribute "aria-invalid" input), message) | input <- elements ["input"] page, Just field <- [attribute "name" input], message <- messages input]
        , testCase "the title of the page starts with a problem, but not after an addition that was applied" $
            forM_ ((,) <$> submissions <*> [(whole, "Collection"), (one, "Article")]) $ \((name, extras, _, _), (scope, heading)) -> do
                let page = render [ReadArticles] scope extras [first']
                    problem = if name `elem` ["none", "applied addition"] then "" else "Not saved: "
                assertEqual name [problem <> heading <> " - Eselsohr"] (map content (elements ["title"] page))
                map content (elements ["h1"] page) @?= [heading]
        , testCase "a listed article names its state, its host, and its day" $ do
            let page = render [ReadArticles] whole plainPage [first', setReadState Read second']
            map content (elements ["p"] page) @?= ["Unread, first.example, added 2026-01-03", "Read, second.example, added 2026-01-02"]
            map (attribute "class") (elements ["li"] page) @?= [Just "unread", Nothing]
        , testCase "a deletion form has a required confirmation, which the browser doesn’t send" $
            forM_ [([ReadArticles, DeleteArticles], [first']), ([DeleteArticles], [])] $ \(permissions, articles) -> do
                let fields = filter isShown (elements ["input"] (render permissions one plainPage articles))
                [(attribute "type" field, attribute "required" field, attribute "name" field) | field <- fields] @?= [(Just "checkbox", Just "", Nothing)]
        , testCase "every identifier is unique, and every reference has a target" . overEveryPage $ \_ page -> do
            let identifiers = mapMaybe (attribute "id") (allElements page)
            identifiers @?= nub identifiers
            [reference | reference <- concatMap references (allElements page), reference `notElem` identifiers] @?= []
        , testCase "every field has a label, and every control in the list refers to the title of its article" . overEveryPage $ \articles page -> do
            [field | (field, around) <- elementsIn ["input"] page, isShown field, null [() | label@(Element "label" _ _) <- around, not (Text.null (Text.strip (content label)))]] @?= []
            let items = elements ["li"] page
            [map content (elements ["h2"] [item]) | item <- items] @?= [[titleOf article] | article <- articles]
            forM_ (zip articles items) $ \(article, item) ->
                [control | control <- elements ["input", "button", "summary"] [item], isShown control, titleOf article `notElem` map content (described page control)] @?= []
        , testCase "a title stays text, of unknown language and direction, and in a block of its own" . overEveryPage $ \articles page -> do
            let showing = [found | found@(element, _) <- withAncestors page, any ((`elem` ownText element) . titleOf) articles]
            assertBool "a title is missing" (length showing >= length articles)
            [element | (element, _) <- showing, (attribute "lang" element, attribute "dir" element) /= (Just "", Just "auto")] @?= []
            [element | (element@(Element "a" _ _), around) <- showing, content element `notElem` [content block | block@(Element "h2" _ _) <- around]] @?= []
            [name | (Element name _ _, _) <- showing, name `notElem` ["a", "input"]] @?= []
        ]

------------------------------------------------------------------------
-- Pages
------------------------------------------------------------------------

-- | Permissions, a scope, and the listed articles, with the action of each form and the folds around it.
grantTable :: [([Permission], Scope, [Article], [(Text, [Text])])]
grantTable =
    [ ([minBound .. maxBound], whole, [first'], [folded "Add an article" "add", visible "state", folded "Edit" "title", folded "Edit" "delete"])
    , ([minBound .. maxBound], whole, [], [visible "add"])
    , ([minBound .. maxBound], one, [first'], [visible "state", folded "Edit" "title", folded "Edit" "delete"])
    , (filter (/= ReadArticles) [minBound .. maxBound], whole, [], [visible "add"])
    , (filter (/= ReadArticles) [minBound .. maxBound], one, [], [visible "delete"])
    , ([ReadArticles, AddArticles], whole, [first'], [folded "Add an article" "add"])
    , ([ReadArticles, AddArticles], one, [first'], [])
    , ([ReadArticles, ChangeTitles], whole, [first'], [folded "Edit" "title"])
    , ([ReadArticles, ChangeReadState], whole, [first'], [visible "state"])
    , ([ReadArticles, DeleteArticles], whole, [first'], [folded "Delete" "delete"])
    , ([ReadArticles, DeleteArticles], one, [first'], [folded "Delete" "delete"])
    , ([ReadArticles], whole, [first'], [])
    , ([DeleteArticles], whole, [], [])
    , ([], whole, [], [])
    ]
  where
    visible action = (action, [])
    folded name action = (action, [name])

{- | What a submission led to, the folds that it opens, and the fields that refer to a message.
A fold has the titles that its label refers to, and a field whether it is marked as invalid and the start of the message.
-}
submissions :: [(String, PageExtras, [([Text], Text)], [(Text, Bool, Text)])]
submissions =
    [ ("none", plainPage, [], [])
    , ("applied addition", plainPage{extrasSubmitted = True}, [], [])
    , ("invalid URL", addition [InvalidUrl], [add], [("url", True, "The URL must")])
    , ("invalid addition", addition [InvalidUrl, InvalidTitle], [add], [("url", True, "The URL must"), ("title", True, "The title mu")])
    , ("stored URL", addition [StoredUrl], [add], [("url", True, "This collect")])
    , ("invalid title", edit TitleInvalid, [second], [("title", True, "The title mu")])
    , ("stale title", edit TitleStale, [second], [("title", False, "This article")])
    , ("stale state", plainPage{extrasRejected = Just (StaleState (articleId second'))}, [], [])
    , ("missing article", plainPage{extrasRejected = Just (StaleState (valid (parseArticleId "123e4567-e89b-42d3-a456-426614174009")))}, [], [])
    ]
  where
    addition problems = plainPage{extrasInput = AddInput "https://submitted.example/" "Submitted" problems}
    edit problem = plainPage{extrasRejected = Just (RejectedTitle (TitleInput (articleId second') (Revision 1) "Submitted") problem)}
    add = ([], "Add an article")
    second = ([titleOf second'], "Edit")

-- | Check the articles that a page lists and the page, for every combination that the module describes.
overEveryPage :: ([Article] -> [Node] -> Assertion) -> Assertion
overEveryPage check =
    forM_ [(permissions, listed, extras) | permissions <- subsequences [ReadArticles, ChangeTitles, ChangeReadState, DeleteArticles, AddArticles], listed <- [(whole, [first', second']), (whole, []), (one, [first'])], (_, extras, _, _) <- submissions] $ \(permissions, (scope, articles), extras) ->
        check (if ReadArticles `elem` permissions then articles else []) (render permissions scope extras articles)

-- | The page for these permissions, which contains the articles only with ReadArticles.
render :: [Permission] -> Scope -> PageExtras -> [Article] -> [Node]
render permissions scope extras articles = parsePage . LazyByteString.toStrict $ renderBearerPage "token" extras (GrantView (Set.fromList permissions) scope Nothing) listed
  where
    listed = if ReadArticles `elem` permissions then Just (map (`Revised` Revision 3) articles) else Nothing

whole, one :: Scope
whole = WholeCollection (valid (parseCollectionId "123e4567-e89b-42d3-a456-426614174000"))
one = case whole of
    WholeCollection collection -> OneArticle collection (articleId first')
    scope -> scope

-- | Two unread articles, the newer one first; their titles contain markup and characters that reverse the text after them.
first', second' :: Article
first' = newArticle (valid (parseArticleId "123e4567-e89b-42d3-a456-426614174002")) (valid (mkTitle "<b>First</b> &amp; \x2069\x202e")) (valid (parseWebUrl "https://first.example/a")) (day 2)
second' = newArticle (valid (parseArticleId "123e4567-e89b-42d3-a456-426614174003")) (valid (mkTitle "\"><script>\x2069\x202e")) (valid (parseWebUrl "https://second.example/b")) (day 1)

titleOf :: Article -> Text
titleOf = renderTitle . articleTitle

valid :: (Show e) => Either e a -> a
valid = either (error . show) id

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

-- | The elements of the page that describe this one.
described :: [Node] -> Node -> [Node]
described page node = [element | reference <- references node, element <- allElements page, attribute "id" element == Just reference]

references :: Node -> [Text]
references = maybe [] Text.words . attribute "aria-describedby"

allElements :: [Node] -> [Node]
allElements = map fst . withAncestors

isShown :: Node -> Bool
isShown = (/= Just "hidden") . attribute "type"

-- | The text that an element shows itself, as its value or beside other elements.
ownText :: Node -> [Text]
ownText = \case
    Element _ attributes children -> [value | ("value", value) <- attributes] <> [text | Content text <- children]
    Content _ -> []
