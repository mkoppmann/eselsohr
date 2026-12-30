{- |
Module      : SharePageTests
Description : Tests of the page with the forms for links

The tests of the pure page compare the choices that each grant gets with a table, and check the structure of the page on every combination of permissions.
The other tests send requests to the application, where an address with the identifier of no existing article never leads to a form for the collection.
"FlowTests" submits the forms, and "NewLinkPageTests" checks that the operation policy accepts every choice.
-}
module SharePageTests (sharePageTests) where

import Assertions (valid)
import Control.Monad (forM_, (>=>))
import Data.ByteString.Lazy qualified as LazyByteString
import Data.List (nub, subsequences)
import Data.Maybe (isJust, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (Title, mkTitle)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Id (ArticleId, parseArticleId, renderArticleId)
import Eselsohr.Listing (Filter (..), unlimited)
import Eselsohr.Store (DescribedGrant (..), GrantSummary (..))
import Eselsohr.Web.Offer (mayShare)
import Eselsohr.Web.SharePage (Shared (..), renderSharePage)
import Holders
import Markup
import RenderedPages
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, testCase, (@?=))
import WebFixtures

sharePageTests :: TestTree
sharePageTests = testGroup "Page with the forms for links" [renderedTests, requestTests]

renderedTests :: TestTree
renderedTests =
    testGroup
        "Page"
        [ testCase "the form offers what a link of its scope can use, and only reading is chosen at first" $
            forM_ choiceTable $ \(depth, chosen, scope, shared, expected) -> do
                let page = render (childAt depth chosen){summaryScope = scope} shared
                assertEqual (show (depth, chosen, scope)) [(value, value == "read", text) | (value, text) <- expected] (choices page)
                contents ["legend"] page @?= ["Whoever has the link can"]
        , testCase "the page tells each holder what the link is about, for whom it works, and what follows from the own link" $ do
            let everyone = "Everyone who has the link can use it until it expires, unless you make it a one-time link. Create a separate link for each person, so that each can be revoked without affecting the others."
                once = ["Make it a one-time link, which only works for whoever opens it first", "A preview in a chat doesn’t use it up. Whoever opens it gets a new address with the same deadline, which works for everyone who has it."]
                sharing' = ["Create link", "Back to your page"]
                feed deadline =
                    [ "In a feed reader"
                    , "A feed shows the newest articles in a feed reader. Create a link for each person who wants one, so that each can be revoked without affecting the others."
                    , "The new link only allows reading all articles with their tags, until it expires. Whoever runs the feed reader can use it too, so a link that allows more has no feed."
                    , days
                    ]
                        <> deadline
                        <> [nameLike "Anna", if null deadline then unseen <> "." else unseen <> seenAbove, "Create feed link"]
                unseen = "The name tells the link apart from others, for example when it should be revoked. Whoever opens the link doesn’t see it"
                seenAbove = ", but those who gave you your own link may."
                days = "Days until the link expires"
                nameLike example = "Name, such as “" <> example <> "” (optional)"
                noChoice = "Without a choice, the link allows nothing."
                told view = [Text.strip (content element) | (element, around) <- elementsIn ["h1", "h2", "p", "label", "button", "a"] view, null [() | Element "fieldset" _ _ <- around] || Text.strip (content element) == noChoice]
                earlier = ["Your own link expires within 9 days, on 2026-01-10 at 00:00 UTC, and the new one no later."]
                own = earlier <> once <> [nameLike "Ben", unseen <> seenAbove]
            told (render ownerGrant SharedCollection)
                @?= ["Share this collection", "With someone else", everyone, days]
                    <> once
                    <> [nameLike "Ben", unseen <> ".", "Create link"]
                    <> feed []
                    <> ["With one of your own devices", "Use the new link on your phone or computer instead of the owner link, with which you opened this page. Keep the owner link in a safe place, because it allows everything and never expires."]
                    <> ["The new link allows reading all articles with their tags, and adding, changing, and deleting articles, until it expires.", "Let the device create further links, which can’t do more than its own", days]
                    <> once
                    <> [nameLike "Phone", "Create link for a device", "Back to your page"]
            told (render (childAt 1 everything) SharedCollection) @?= ["Share this collection", "With someone else", everyone, days] <> own <> ["Create link"] <> feed earlier <> ["Back to your page"]
            told (render (childAt 1 everything) (SharedArticle target (Just title))) @?= ["Share this article", "<b>First</b> &amp; \x2069\x202e", everyone, days] <> own <> sharing'
            told (render (childAt 1 [AddArticles, Delegate]) SharedCollection) @?= ["Share this collection", everyone, noChoice, days] <> own <> sharing'
        , testCase "a browser accepts only the limits, lifetimes, and names that the server does" $
            [map (`attribute` field) ["name", "min", "max", "required", "maxlength"] | field <- elements ["input"] (render (childAt 1 [AddArticles, Delegate]) SharedCollection), attribute "type" field `elem` [Just "number", Just "text"]]
                @?= [[Just "additions", Just "1", Just "1000", Nothing, Nothing], [Just "days", Just "1", Just "36500", Just "", Nothing], [Just "name", Nothing, Nothing, Nothing, Just "100"]]
        , testCase "the choice of reading is described by what the others do without it" $ do
            let deletion = "Without reading, deleting only works for articles that someone knows from another link."
            forM_
                [ (SharedCollection, [ChangeTitles, DeleteArticles], ["To change titles, the link also has to allow reading. " <> deletion])
                , (SharedCollection, [ChangeTitles, ChangeReadState], ["To mark articles as read or change titles, the link also has to allow reading."])
                , (SharedCollection, [ChangeTags, ChangeTitles, ChangeReadState], ["To mark articles as read, change titles, or change tags, the link also has to allow reading."])
                , (SharedCollection, [AddArticles, DeleteArticles], [deletion])
                , (SharedCollection, [AddArticles], [])
                , (SharedArticle target Nothing, [ChangeTitles, DeleteArticles], ["To change its title, the link also has to allow reading."])
                , (SharedArticle target Nothing, [ChangeTags], ["To change its tags, the link also has to allow reading."])
                , (SharedArticle target Nothing, [DeleteArticles], [])
                ]
                $ \(shared, others, expected) -> do
                    let page = render (childAt 1 (ReadArticles : Delegate : others)) shared
                    [map content (described page box) | box <- elements ["input"] page, attribute "type" box == Just "checkbox", attribute "value" box == Just "read"] @?= [expected]
        , testCase "whoever can pass on reading gets a form for a feed, and the owner one for a device, but only for the collection" $ do
            let shown page = (contents ["h2"] page, contents ["button"] page)
            shown (render ownerGrant SharedCollection) @?= (["With someone else", "In a feed reader", "With one of your own devices"], ["Create link", "Create feed link", "Create link for a device"])
            shown (render ownerGrant (SharedArticle target (Just title))) @?= ([], ["Create link"])
            shown (render (childAt 1 [ReadArticles, Delegate]) SharedCollection) @?= (["With someone else", "In a feed reader"], ["Create link", "Create feed link"])
            shown (render (childAt 1 (allBut [ReadArticles])) SharedCollection) @?= ([], ["Create link"])
            [(attribute "value" field, attribute "type" field, isJust (attribute "checked" field)) | form <- drop 1 (elements ["form"] (render ownerGrant SharedCollection)), field <- elements ["input"] [form], attribute "name" field == Just "permission"]
                @?= [(Just "read", Just "hidden", False), (Just "read add title tags state delete", Just "hidden", False), (Just "delegate inspect revoke", Just "checkbox", False)]
        , testCase "every form states its scope and lifetime once, and all but the one for a feed offer a one-time link without choosing it" . overEveryPage $ \shared page ->
            forM_ (elements ["form"] page) $ \form -> do
                let values name = [attribute "value" field | field <- elements ["input"] [form], attribute "name" field == Just name]
                values "scope" @?= [Just (case shared of SharedArticle identifier _ -> renderArticleId identifier; _ -> "collection")]
                length (values "days") @?= 1
                [(attribute "type" field, attribute "value" field, attribute "checked" field, map (Text.isPrefixOf "A preview in a chat doesn’t use it up." . content) (described page field)) | field <- elements ["input"] [form], attribute "name" field == Just "one-time"]
                    @?= [(Just "checkbox", Just "yes", Nothing, [True]) | contents ["button"] [form] /= ["Create feed link"]]
        , testCase "a form offers a limit of additions, which it leaves empty, exactly if it offers to let the link add articles" . overEveryPage $ \_ page ->
            forM_ (elements ["form"] page) $ \form -> do
                let fields name node = [field | field <- elements ["input"] [node], attribute "name" field == Just name]
                [(Text.strip (content label), attribute "value" field, map content (described page field)) | label <- elements ["label"] [form], field <- fields "additions" label]
                    @?= [("Add at most this many articles (optional)", Nothing, ["Everyone who has the link shares this number. Leave it empty for no limit."]) | choice <- fields "permission" form, attribute "value" choice == Just "add"]
        , testCase "a form that offers reading and adding warns that a link with both shows the articles" . overEveryPage $ \_ page ->
            forM_ (elements ["fieldset"] page) $ \choices' -> do
                let offers = [value | field <- elements ["input"] [choices'], Just value <- [attribute "value" field]]
                [(attribute "class" note, content note) | field <- elements ["input"] [choices'], attribute "value" field == Just "add", note <- described page field]
                    @?= [(Just "with-reading", "The link also shows all articles, unless you uncheck reading.") | all (`elem` offers) ["read", "add"]]
        , testCase "the way back and the target of the forms keep the list, its page, and the article" $ do
            let reader = childAt 1 [ReadArticles, Delegate]
                addresses shared grant = (mapMaybe (attribute "action") (elements ["form"] page), mapMaybe (attribute "href") (elements ["a"] page))
                  where
                    page = parsePage (LazyByteString.toStrict (renderSharePage "token" (unlimited Everything 2) (DescribedGrant (day 0) grant) shared))
                place = renderArticleId target
            addresses SharedCollection reader @?= (replicate 2 "/b/token/link?all&page=2", ["/b/token?all&page=2"])
            addresses (SharedArticle target (Just title)) reader @?= (["/b/token/link?all&page=2&article=" <> place], ["/b/token?all&page=2#" <> anchorOf target])
            addresses (SharedArticle target (Just title)) reader{summaryScope = one} @?= (["/b/token/link?all&page=2&article=" <> place], ["/b/token?all&page=2"])
            addresses (SharedArticle target Nothing) reader{summaryPermissions = Set.fromList [DeleteArticles, Delegate], summaryIssuable = Set.singleton DeleteArticles} @?= (["/b/token/link?all&page=2&article=" <> place], ["/b/token?all&page=2"])
            addresses SharedNothing reader @?= ([], ["/b/token?all&page=2"])
        , testCase "every identifier is unique, every reference has a target, and every field has a label" . overEveryPage $ \_ page -> disconnected page @?= []
        , testCase "the title of the article stays text, of unknown language and direction, and in a block of its own" $ do
            let page = render (childAt 1 [ReadArticles, Delegate]) (SharedArticle target (Just title))
            [(attribute "lang" block, attribute "dir" block, content block) | (Element "strong" _ _, block@(Element "p" _ _) : _) <- withAncestors page] @?= [(Just "", Just "auto", "<b>First</b> &amp; \x2069\x202e")]
        ]

requestTests :: TestTree
requestTests =
    testGroup
        "Requests"
        [ testCase "a holder who can’t create links gets its own page without a button, also if only links to one article would do nothing" . withOwner $ \owner -> do
            store owner [stored]
            forM_ [permitting (allBut [Delegate]), (permitting (allBut [Delegate])){onlyFor = Just stored}] $ \link -> do
                holder <- addLink owner link
                own <- open holder
                own `lacks` ["/link"]
                forM_ ["/link", "/link?article=" <> identifierOf stored, "/link?article"] $ openAt holder >=> assertSameResponse own

            contributor <- addLink owner (permitting [AddArticles, Delegate])
            own <- open contributor
            openAt contributor ("/link?article=" <> identifierOf stored) >>= assertSameResponse own
        , testCase "an article that is gone, or a malformed identifier, has no form" . withOwner $ \owner -> do
            store owner [stored]
            forM_ ["=" <> identifierOf missing, "=" <> Text.toUpper (identifierOf stored), "=collection", "=", "=%FF", ""] $ \value -> do
                response <- openAt owner ("/link?article" <> value)
                let page = pageOf response
                (value, exchangeStatus response, elements ["form"] page) @?= (value, 200, [])
                [content message | message <- elements ["p"] page, attribute "class" message == Just "error"] @?= ["This article no longer exists, so it can’t be shared."]
        , testCase "a holder who can’t read gets a form without a title, whether the article exists or not" . withOwner $ \owner -> do
            store owner [stored]
            holder <- addLink owner (permitting [DeleteArticles, Delegate])
            [existing, gone] <- mapM (openAt holder . ("/link?article=" <>) . identifierOf) [stored, missing]
            existing `lacks` ["Stored"]
            choices (pageOf existing) @?= [("delete", False, "delete the article permanently"), ("delegate", False, "create further links to the article, which can’t do more than this one")]
            contents ["main"] (pageOf gone) @?= contents ["main"] (pageOf existing)
        , testCase "a link limited to one article shares this article, whatever the address says" . withOwner $ \owner -> do
            store owner [stored, other]
            holder <- addLink owner (permitting [ReadArticles, Delegate]){onlyFor = Just stored}
            pages <- mapM (openAt holder) ["/link", "/link?article=" <> identifierOf other, "/link?article"]
            nub (map exchangeBody pages) @?= take 1 (map exchangeBody pages)
            forM_ pages (`contains` ["value=\"" <> identifierOf stored <> "\""])
        ]
  where
    stored = numberedArticle 1
    other = numberedArticle 2
    missing = numberedArticle 3

------------------------------------------------------------------------
-- Pages
------------------------------------------------------------------------

-- | The depth, permissions, and scope of a grant, and what its page is about, with the value and the text of each choice.
choiceTable :: [(Int, [Permission], Scope, Shared, [(Text, Text)])]
choiceTable =
    [ (1, everything, whole, SharedCollection, collectionChoices <> [("delegate inspect revoke", furtherLinks)])
    , (3, everything, whole, SharedCollection, collectionChoices)
    , (1, everything, whole, oneShared, articleChoices <> [("delegate inspect revoke", furtherLinksTo)])
    , (3, everything, one, oneShared, articleChoices)
    , (2, [ReadArticles, Delegate, RevokeLinks], whole, SharedCollection, take 1 collectionChoices <> [("delegate revoke", furtherLinks)])
    , (3, allBut [ReadArticles], whole, SharedCollection, [("add", "add articles")])
    , (3, allBut [ReadArticles], one, SharedArticle target Nothing, [("delete", "delete the article permanently")])
    , (1, [AddArticles, Delegate], whole, SharedCollection, [("add", "add articles"), ("delegate", furtherLinks)])
    ]
  where
    oneShared = SharedArticle target (Just title)
    collectionChoices = [("read", "read all articles with their tags, also those added later"), ("add", "add articles"), ("state", "mark articles as read or unread, for everyone"), ("title", "change titles"), ("tags", "change tags"), ("delete", "delete articles permanently")]
    articleChoices = [("read", "read the article and its tags"), ("state", "mark the article as read or unread, for everyone"), ("title", "change the title of the article"), ("tags", "change the tags of the article"), ("delete", "delete the article permanently")]
    furtherLinks = "create further links, which can’t do more than this one"
    furtherLinksTo = "create further links to the article, which can’t do more than this one"

-- | The value of each choice of the form to share, whether it is chosen at first, and its text.
choices :: [Node] -> [(Text, Bool, Text)]
choices page =
    [ (value, isJust (attribute "checked" box), Text.strip (content label))
    | fields <- elements ["fieldset"] page
    , label <- elements ["label"] [fields]
    , box <- elements ["input"] [label]
    , attribute "type" box == Just "checkbox"
    , Just value <- [attribute "value" box]
    ]

-- | Check what a page is about and the page, for each set of permissions that gets one, as the owner and as another holder.
overEveryPage :: (Shared -> [Node] -> Assertion) -> Assertion
overEveryPage check =
    forM_ [(grant, shared) | permissions <- subsequences [minBound .. maxBound], (scope, shared) <- pages, deadline <- [Nothing, Just (day 9)], let { grant = summaryAt 1 (Set.fromList permissions) scope deadline }, mayShare grant (summaryScope grant)] $ \(grant, shared) ->
        check shared (render grant shared)
  where
    pages = [(whole, SharedCollection), (whole, SharedArticle target (Just title)), (one, SharedArticle target Nothing), (whole, SharedNothing)]

ownerGrant :: GrantSummary
ownerGrant = summaryAt 0 (Set.fromList everything) whole Nothing

-- | A grant for the collection at this depth, with these permissions.
childAt :: Int -> [Permission] -> GrantSummary
childAt depth chosen = summaryAt depth (Set.fromList chosen) whole (Just (day 9))

render :: GrantSummary -> Shared -> [Node]
render grant = parsePage . LazyByteString.toStrict . renderSharePage "token" (unlimited OnlyUnread 1) (DescribedGrant (day 0) grant)

whole, one :: Scope
whole = WholeCollection
one = OneArticle target

target :: ArticleId
target = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174002")

title :: Title
title = valid (mkTitle "<b>First</b> &amp; \x2069\x202e")
