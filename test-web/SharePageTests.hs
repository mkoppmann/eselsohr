{- |
Module      : SharePageTests
Description : Tests of the page with the forms for links

The tests of the pure page compare the choices that each grant gets with a table, and check the structure of the page on every combination of permissions.
The other tests send requests to the application, where an address with the identifier of no existing article never leads to a form for the collection.
"FlowTests" submits the forms, and "LinkPageTests" checks that the operation policy accepts every choice.
-}
module SharePageTests (sharePageTests) where

import Control.Monad (forM_)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.List (nub, subsequences)
import Data.Maybe (isJust, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Eselsohr.Article (Title, mkTitle)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Id (ArticleId, parseArticleId, parseCollectionId, renderArticleId)
import Eselsohr.Link (LinkScope (..))
import Eselsohr.Listing (Filter (..), unlimited)
import Eselsohr.Store (DescribedGrant (..), GrantSummary (..))
import Eselsohr.Store.Runtime (CollectionHost)
import Eselsohr.Web.Offer (mayShare, ownScope)
import Eselsohr.Web.SharePage (Shared (..), renderSharePage)
import Markup
import Network.HTTP.Types (Query)
import Network.Wai (pathInfo, queryString)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, testCase, (@?=))
import WebFixtures

sharePageTests :: TestTree
sharePageTests =
    testGroup
        "Page with the forms for links"
        [ testCase "the form offers what a link of its scope can use, and only reading is chosen at first" $
            forM_ choiceTable $ \(depth, permissions, scope, shared, expected) -> do
                let page = render (summaryAt depth (Set.fromList permissions) scope (Just (day 9))) shared
                assertEqual (show (depth, permissions, scope)) [(value, value == "read", text) | (value, text) <- expected] (choices page)
                map content (elements ["legend"] page) @?= ["Whoever has the link can"]
        , testCase "the page tells each holder what the link is about, for whom it works, and what follows from the own link" $ do
            let everything = Set.fromList [minBound .. maxBound]
                everyone = "Everyone who has the link can use it until it expires, unless you make it a one-time link."
                once = ["Make it a one-time link, which only works for whoever opens it first", "A preview in a chat doesn’t use it up. Whoever opens it gets a new address with the same deadline, which works for everyone who has it."]
                sharing' = ["Create link", "Back to your page"]
                days = "Days until the link expires"
                named example = "Name, such as “" <> example <> "” (optional)"
                noChoice = "Without a choice, the link allows nothing."
                told view = [Text.strip (content element) | (element, around) <- elementsIn ["h1", "h2", "p", "label", "button", "a"] view, null [() | Element "fieldset" _ _ <- around] || Text.strip (content element) == noChoice]
                holderOf permissions scope = summaryAt 1 permissions scope (Just (day 9))
                own = ["Your own link expires within 9 days, on 2026-01-10 at 00:00 UTC, and the new one no later."] <> once <> [named "Book club", "Whoever opens the link doesn’t see its name, but those who gave you your own link may."]
            told (render (summaryAt 0 everything whole Nothing) SharedCollection)
                @?= ["Share this collection", "With someone else", everyone, days]
                    <> once
                    <> [named "Book club", "Whoever opens the link doesn’t see its name.", "Create link"]
                    <> ["With one of your own devices", "Use the new link on your phone or computer instead of the owner link, with which you opened this page. Keep the owner link in a safe place, because it allows everything and never expires."]
                    <> ["The new link allows reading all articles with their tags, and adding, changing, and deleting articles, until it expires.", "Let the device create further links, which can’t do more than its own", days]
                    <> once
                    <> [named "Phone", "Create link for a device", "Back to your page"]
            told (render (holderOf everything whole) SharedCollection) @?= ["Share this collection", everyone, days] <> own <> sharing'
            told (render (holderOf everything whole) (SharedArticle article (Just title))) @?= ["Share this article", "<b>First</b> &amp; \x2069\x202e", everyone, days] <> own <> sharing'
            told (render (holderOf (Set.fromList [AddArticles, Delegate]) whole) SharedCollection) @?= ["Share this collection", everyone, noChoice, days] <> own <> sharing'
        , testCase "a browser accepts only the limits, lifetimes, and names that the server does" $
            [map (`attribute` field) ["name", "min", "max", "required", "maxlength"] | field <- elements ["input"] (render (summaryAt 1 (Set.fromList [AddArticles, Delegate]) whole (Just (day 9))) SharedCollection), attribute "type" field `elem` [Just "number", Just "text"]]
                @?= [[Just "additions", Just "1", Just "1000", Nothing, Nothing], [Just "days", Just "1", Just "36500", Just "", Nothing], [Just "name", Nothing, Nothing, Nothing, Just "100"]]
        , testCase "the choice of reading is described by what the others do without it" $ do
            let deletion = "Without reading, deleting only works for articles that someone knows from another link."
            forM_ [(SharedCollection, [ChangeTitles, DeleteArticles], ["To change titles, the link also has to allow reading. " <> deletion]), (SharedCollection, [ChangeTitles, ChangeReadState], ["To mark articles as read or change titles, the link also has to allow reading."]), (SharedCollection, [ChangeTags, ChangeTitles, ChangeReadState], ["To mark articles as read, change titles, or change tags, the link also has to allow reading."]), (SharedCollection, [AddArticles, DeleteArticles], [deletion]), (SharedCollection, [AddArticles], []), (SharedArticle article Nothing, [ChangeTitles, DeleteArticles], ["To change its title, the link also has to allow reading."]), (SharedArticle article Nothing, [ChangeTags], ["To change its tags, the link also has to allow reading."]), (SharedArticle article Nothing, [DeleteArticles], [])] $ \(shared, others, expected) -> do
                let page = render (summaryAt 1 (Set.fromList (ReadArticles : Delegate : others)) whole (Just (day 9))) shared
                [map content (described page box) | box <- elements ["input"] page, attribute "value" box == Just "read"] @?= [expected]
        , testCase "a grant whose links could do nothing gets no forms" $
            forM_ [(1, [ReadArticles, AddArticles], LinkToCollection), (4, [minBound .. maxBound], LinkToCollection), (1, [Delegate, InspectLinks, RevokeLinks], LinkToCollection), (1, [ChangeTitles, ChangeTags, ChangeReadState, DeleteArticles, Delegate], LinkToCollection), (1, [AddArticles, ChangeTitles, ChangeTags, Delegate], LinkToArticle article)] $ \(depth, permissions, scope) ->
                (depth, permissions, mayShare (summaryAt depth (Set.fromList permissions) whole Nothing) scope) @?= (depth, permissions, False)
        , testCase "only the owner gets a form for a device, and only for the collection" $ do
            let owner = summaryAt 0 (Set.fromList [minBound .. maxBound]) whole Nothing
                holder = summaryAt 1 (Set.fromList [minBound .. maxBound]) whole (Just (day 9))
                shown page = (map content (elements ["h2"] page), map content (elements ["button"] page))
            shown (render owner SharedCollection) @?= (["With someone else", "With one of your own devices"], ["Create link", "Create link for a device"])
            shown (render owner (SharedArticle article (Just title))) @?= ([], ["Create link"])
            shown (render holder SharedCollection) @?= ([], ["Create link"])
            [(attribute "value" field, attribute "type" field, isJust (attribute "checked" field)) | form <- drop 1 (elements ["form"] (render owner SharedCollection)), field <- elements ["input"] [form], attribute "name" field == Just "permission"]
                @?= [(Just "read add title tags state delete", Just "hidden", False), (Just "delegate inspect revoke", Just "checkbox", False)]
        , testCase "every form states its scope and lifetime once, and offers a one-time link without choosing it" . overEveryPage $ \shared page ->
            forM_ (elements ["form"] page) $ \form -> do
                let values name = [attribute "value" field | field <- elements ["input"] [form], attribute "name" field == Just name]
                values "scope" @?= [Just (case shared of SharedArticle identifier _ -> renderArticleId identifier; _ -> "collection")]
                length (values "days") @?= 1
                [(attribute "type" field, attribute "value" field, attribute "checked" field, map (Text.isPrefixOf "A preview in a chat doesn’t use it up." . content) (described page field)) | field <- elements ["input"] [form], attribute "name" field == Just "one-time"]
                    @?= [(Just "checkbox", Just "yes", Nothing, [True])]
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
            let reader = summaryAt 1 (Set.fromList [ReadArticles, Delegate]) whole Nothing
                addresses shared grant = (mapMaybe (attribute "action") (elements ["form"] page), mapMaybe (attribute "href") (elements ["a"] page))
                  where
                    page = parsePage (LazyByteString.toStrict (renderSharePage "token" (unlimited Everything 2) (DescribedGrant (day 0) grant) shared))
                place = renderArticleId article
            addresses SharedCollection reader{summaryExpiresAt = Just (day 9)} @?= (["/b/token/link?all&page=2"], ["/b/token?all&page=2"])
            addresses (SharedArticle article (Just title)) reader @?= (["/b/token/link?all&page=2&article=" <> place], ["/b/token?all&page=2#" <> anchorOf article])
            addresses (SharedArticle article (Just title)) reader{summaryScope = one} @?= (["/b/token/link?all&page=2&article=" <> place], ["/b/token?all&page=2"])
            addresses (SharedArticle article Nothing) reader{summaryPermissions = Set.fromList [DeleteArticles, Delegate], summaryIssuable = Set.singleton DeleteArticles} @?= (["/b/token/link?all&page=2&article=" <> place], ["/b/token?all&page=2"])
            addresses SharedNothing reader @?= ([], ["/b/token?all&page=2"])
        , testCase "every identifier is unique, every reference has a target, and every field has a label" . overEveryPage $ \_ page -> disconnected page @?= []
        , testCase "the title of the article stays text, of unknown language and direction, and in a block of its own" $ do
            let page = render (summaryAt 1 (Set.fromList [ReadArticles, Delegate]) whole Nothing) (SharedArticle article (Just title))
            [(attribute "lang" block, attribute "dir" block, content block) | (Element "strong" _ _, block@(Element "p" _ _) : _) <- withAncestors page] @?= [(Just "", Just "auto", "<b>First</b> &amp; \x2069\x202e")]
        , testCase "a holder who can’t create links gets its own page without a button, also if only links to one article would do nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            stored <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Stored" "https://example.com/stored" (day 0)
            let allBut permission = Set.delete permission (Set.fromList [minBound .. maxBound])
            forM_ [(1, allBut Delegate, WholeCollection (collectionIdentifier owner)), (2, allBut Delegate, OneArticle (collectionIdentifier owner) stored)] $ \(number, permissions, scope) -> do
                holder <- addGrant owner number permissions scope later
                own <- answerOf host (pageRequest holder)
                assertMissing (exchangeBody own) "/link"
                forM_ [[], [("article", Just (encodeUtf8 (renderArticleId stored)))], [("article", Nothing)]] $ \query -> do
                    answer <- sharing host holder query
                    assertSameResponse own answer

            contributor <- addGrant owner 3 (Set.fromList [AddArticles, Delegate]) (WholeCollection (collectionIdentifier owner)) later
            own <- answerOf host (pageRequest contributor)
            sharing host contributor [("article", Just (encodeUtf8 (renderArticleId stored)))] >>= assertSameResponse own
        , testCase "an article that is gone, or a malformed identifier, has no form" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Stored" "https://example.com/stored" (day 0)
            forM_ [Just "123e4567-e89b-42d3-a456-426614174009", Just "123E4567-e89b-42d3-a456-426614174002", Just "collection", Just "", Just "\xff", Nothing] $ \named -> do
                response <- sharing host (ownerToken owner) [("article", named)]
                let page = parsePage (exchangeBody response)
                (named, exchangeStatus response, elements ["form"] page) @?= (named, 200, [])
                [content message | message <- elements ["p"] page, attribute "class" message == Just "error"] @?= ["This article no longer exists, so it can’t be shared."]
        , testCase "a holder who can’t read gets a form without a title, whether the article exists or not" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Stored" "https://example.com/stored" (day 0)
            holder <- addGrant owner 1 (Set.fromList [DeleteArticles, Delegate]) (WholeCollection (collectionIdentifier owner)) later
            [stored, missing] <- mapM (\identifier -> exchangeBody <$> sharing host holder [("article", Just identifier)]) ["123e4567-e89b-42d3-a456-426614174002", "123e4567-e89b-42d3-a456-426614174009"]
            assertMissing stored "Stored"
            choices (parsePage stored) @?= [("delete", False, "delete the article permanently"), ("delegate", False, "create further links to the article, which can’t do more than this one")]
            map content (elements ["main"] (parsePage missing)) @?= map content (elements ["main"] (parsePage stored))
        , testCase "a link limited to one article shares this article, whatever the address says" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Target" "https://example.com/target" (day 0)
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174003" "Other" "https://example.com/other" (day 0)
            holder <- addGrant owner 1 (Set.fromList [ReadArticles, Delegate]) (OneArticle (collectionIdentifier owner) target) later
            pages <- mapM (fmap exchangeBody . sharing host holder) [[], [("article", Just "123e4567-e89b-42d3-a456-426614174003")], [("article", Nothing)]]
            nub pages @?= take 1 pages
            mapM_ (`assertContains` "value=\"123e4567-e89b-42d3-a456-426614174002\"") pages
        ]

sharing :: CollectionHost -> Text -> Query -> IO Exchange
sharing host bearer query = answerOf host (pageRequest bearer){pathInfo = ["b", bearer, "link"], queryString = query}

------------------------------------------------------------------------
-- Pages
------------------------------------------------------------------------

-- | The depth, permissions, and scope of a grant, and what its page is about, with the value and the text of each choice.
choiceTable :: [(Int, [Permission], Scope, Shared, [(Text, Text)])]
choiceTable =
    [ (1, [minBound .. maxBound], whole, SharedCollection, collectionChoices <> [("delegate inspect revoke", furtherLinks)])
    , (3, [minBound .. maxBound], whole, SharedCollection, collectionChoices)
    , (1, [minBound .. maxBound], whole, oneShared, articleChoices <> [("delegate inspect revoke", furtherLinksTo)])
    , (3, [minBound .. maxBound], one, oneShared, articleChoices)
    , (2, [ReadArticles, Delegate, RevokeLinks], whole, SharedCollection, take 1 collectionChoices <> [("delegate revoke", furtherLinks)])
    , (3, filter (/= ReadArticles) [minBound .. maxBound], whole, SharedCollection, [("add", "add articles")])
    , (3, filter (/= ReadArticles) [minBound .. maxBound], one, SharedArticle article Nothing, [("delete", "delete the article permanently")])
    , (1, [AddArticles, Delegate], whole, SharedCollection, [("add", "add articles"), ("delegate", furtherLinks)])
    ]
  where
    oneShared = SharedArticle article (Just title)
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
    forM_ [(grant, shared) | permissions <- subsequences [minBound .. maxBound], (scope, shared) <- pages, deadline <- [Nothing, Just (day 9)], let { grant = summaryAt 1 (Set.fromList permissions) scope deadline }, mayShare grant (ownScope grant)] $ \(grant, shared) ->
        check shared (render grant shared)
  where
    pages = [(whole, SharedCollection), (whole, SharedArticle article (Just title)), (one, SharedArticle article Nothing), (whole, SharedNothing)]

render :: GrantSummary -> Shared -> [Node]
render grant = parsePage . LazyByteString.toStrict . renderSharePage "token" (unlimited OnlyUnread 1) (DescribedGrant (day 0) grant)

whole, one :: Scope
whole = WholeCollection (valid (parseCollectionId "123e4567-e89b-42d3-a456-426614174000"))
one = OneArticle (valid (parseCollectionId "123e4567-e89b-42d3-a456-426614174000")) article

article :: ArticleId
article = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174002")

title :: Title
title = valid (mkTitle "<b>First</b> &amp; \x2069\x202e")
