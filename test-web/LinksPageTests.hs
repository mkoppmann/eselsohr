{- |
Module      : LinksPageTests
Description : Tests of the page that lists the links below the presented one

The pure tests render invented trees and read the pages as trees of elements.
The other tests create links through the application, as a holder does, and compare what each holder sees and can revoke.
No page may contain a bearer except the presented one, or anything about the presented link, one above, or one beside it.
-}
module LinksPageTests (linksPageTests) where

import Control.Monad (forM, forM_, zipWithM_, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Foldable (toList)
import Data.List qualified as List
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Tree (Tree (..))
import Eselsohr.Article (mkTitle)
import Eselsohr.Capability (OneTime (..), Permission (..), Scope (..))
import Eselsohr.Id (CapabilityId, parseCapabilityId, parseCollectionId, renderArticleId, renderCapabilityId)
import Eselsohr.Link (mkLinkName)
import Eselsohr.Store (LinkList (..), LinkTarget (..), ListedLink (..))
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Web.LinksPage (renderLinksPage)
import Markup
import Network.HTTP.Types (renderSimpleQuery)
import Network.Wai (Request (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import WebFixtures

linksPageTests :: TestTree
linksPageTests = testGroup "List of links" [renderedTests, holderTests, revocationTests]

------------------------------------------------------------------------
-- Rendered lists
------------------------------------------------------------------------

renderedTests :: TestTree
renderedTests =
    testGroup
        "Pages"
        [ testCase "each link stands before those created with it, and names the one that it was created with" $ do
            let page = rendered 1 [Node (link 1) [Node (link 2) [Node (link 3) []], Node (link 4) []], Node (link 5) []]
            [(nameOf item, map content (elements ["a"] [item]), count item) | item <- listed page]
                @?= [ ("Link 1", [], ["3 links depend on it."])
                    , ("Link 2", ["Link 1"], ["1 link depends on it."])
                    , ("Link 3", ["Link 2"], [])
                    , ("Link 4", ["Link 1"], [])
                    , ("Link 5", [], [])
                    ]
        , testCase "an entry says what its link is about, what it permits, and when it expires or that it has expired" $ do
            let reader = (link 1){linkPermissions = Set.singleton ReadArticles}
                about target deadline = reader{linkTarget = target, linkExpiresAt = deadline}
                title = SingleArticle (Just (valid (mkTitle "<b>Title</b>")))
                descriptions item = map content (elements ["h2", "p", "li"] (childrenOf item))
            map descriptions (listed (rendered 1 [Node each [] | each <- [reader, about title (day 1), about (SingleArticle Nothing) (day 0), reader{linkName = Nothing, linkPermissions = Set.empty, linkExpiresAt = day (-1)}, reader{linkPermissions = Set.fromList [AddArticles, ChangeTitles]}]]))
                @?= [ ["Link 1", "Link to the collection", "Whoever has the link can", "read all articles with their tags, also those added later", "It expires within 7 days, on 2026-01-08 at 00:00 UTC."]
                    , ["Link 1", "Link to one article:", "<b>Title</b>", "Whoever has the link can", "read the article and its tags", "It expires within 24 hours, on 2026-01-02 at 00:00 UTC."]
                    , ["Link 1", "Link to one article", "Whoever had the link could", "read the article and its tags", "It expired on 2026-01-01 at 00:00 UTC."]
                    , ["Link without a name", "Link to the collection", "Whoever had the link could do nothing with it.", "It expired on 2025-12-31 at 00:00 UTC."]
                    , ["Link 1", "Link to the collection", "Whoever has the link can", "add articles", "To change titles, the link also has to allow reading.", "It expires within 7 days, on 2026-01-08 at 00:00 UTC."]
                    ]
        , testCase "an entry says how many articles its link can still add if this is limited, and that no link below it can" $ do
            let limited number = (link 1){linkPermissions = Set.fromList [AddArticles, Delegate], linkAdditionsLeft = Just number}
                reading number = (limited number){linkPermissions = Set.fromList [ReadArticles, AddArticles, Delegate]}
                counted = "Adding an article that the collection already contains counts too."
                further = "create further links, which can’t add articles or do more than this one"
                about item = drop 2 (map content (elements ["h2", "p", "li"] (childrenOf item)))
            map (List.init . about) (listed (rendered 1 [Node each [] | each <- [limited 2, limited 1, limited 0, reading 0, (limited 2){linkExpiresAt = day 0}, (reading 2){linkTarget = SingleArticle Nothing}]]))
                @?= [ ["Whoever has the link can", "add at most 2 more articles", counted]
                    , ["Whoever has the link can", "add at most 1 more article", counted]
                    , ["Whoever has the link can", "add no more articles"]
                    , ["Whoever has the link can", "read all articles with their tags, also those added later", "add no more articles", further]
                    , ["Whoever had the link could", "add at most 2 more articles", counted]
                    , ["Whoever has the link can", "read the article and its tags", "create further links to the article, which can’t do more than this one"]
                    ]
        , testCase "an entry says whether a one-time link was opened, and what to do then as long as it can be used" $ do
            let once state = (link 1){linkPermissions = Set.singleton AddArticles, linkOneTime = Just state}
                expired entry = entry{linkExpiresAt = day 0}
                article = (once Unopened){linkPermissions = Set.singleton ReadArticles, linkTarget = SingleArticle Nothing}
                trees = [Node each [] | each <- [once Unopened, once Opened, expired (once Unopened), expired (once Opened), article, article{linkTarget = SingleArticle (Just (valid (mkTitle "Title")))}]]
                sentences page = [takeWhile (not . Text.isPrefixOf "It expire") (map content (elements ["p"] [item])) | item <- listed page]
                opened = "Someone opened the link and got a new address, and the one that was sent stopped working."
                advice remedy = " If this wasn’t the person it was meant for, or the new address was lost, " <> remedy <> " and create another one."
                expected remedy =
                    [ ["One-time link to the collection", "Nobody has opened the link yet.", "Whoever opens the link can"]
                    , ["One-time link to the collection", opened <> advice remedy, "Whoever has the new address can"]
                    , ["One-time link to the collection", "Nobody opened the link.", "The link would have let whoever opened it"]
                    , ["One-time link to the collection", opened, "Whoever had the new address could"]
                    , ["One-time link to one article", "Nobody has opened the link yet.", "Whoever opens the link can"]
                    , ["One-time link to one article:", "Title", "Nobody has opened the link yet.", "Whoever opens the link can"]
                    ]
            sentences (renderedFor owner 1 trees) @?= expected "revoke the link"
            sentences (rendered 1 trees) @?= expected "ask the owner of the collection to revoke the link"
        , testCase "every element with a name or a title has an unknown language and direction, and a block of its own" $ do
            let named = (link 1){linkName = Just (valid (mkLinkName "<i>Name</i> \x2069\x202e")), linkTarget = SingleArticle (Just (valid (mkTitle "Title")))}
                page = rendered 1 [Node named [Node (link 2) []]]
            [(name, attribute "lang" element, attribute "dir" element, [block | Element block _ _ <- take 1 around]) | (element@(Element name _ _), around) <- withAncestors page, attribute "dir" element == Just "auto" && content element /= "Link 2"]
                @?= [("h2", Just "", Just "auto", ["li"]), ("p", Just "", Just "auto", ["li"]), ("a", Just "", Just "auto", ["p"])]
            length [() | element <- allElements page, Element _ _ [Content text] <- [element], text `elem` ["<i>Name</i> \x2069\x202e", "Title"]] @?= 3
        , testCase "the heading of a link without a name differs from a name with the same words" $ do
            let page = rendered 1 [Node (link 1){linkName = name} [] | name <- [Nothing, Just (valid (mkLinkName "Link without a name"))]]
            [(content heading, attribute "class" heading) | heading <- elements ["h2"] page] @?= [("Link without a name", Just "quiet"), ("Link without a name", Nothing)]
        , testCase "every link is on exactly one page, and each reference leads to its place" $ do
            let trees = [Node (link number) [Node (link (number + 1)) [], Node (link (number + 2)) []] | number <- [1, 4 .. 118]]
                pages = [(number, rendered number trees) | number <- [1 .. 3]]
                placed = [(identifier, addressOf number) | (number, page) <- pages, Just identifier <- map (attribute "id") (listed page)]
            map fst placed @?= map (renderCapabilityId . linkId) (concatMap toList trees)
            map (length . listed . snd) pages @?= [50, 50, 20]
            let places = [Text.breakOn "#" address | (_, page) <- pages, Just address <- map (attribute "href") (elements ["a"] (listed page))]
            length places @?= 80
            forM_ places $ \(address, fragment) -> lookup (Text.drop 1 fragment) placed @?= Just address
        , testCase "a number outside the list selects the nearest page" $ do
            let trees = [Node (link number) [] | number <- [1 .. 51]]
                navigation page = [(attribute "rel" item, attribute "href" item, content item) | Element "nav" [("class", "pages"), _] children <- elements ["nav"] page, item <- elements ["a", "span"] children]
            forM_ [(0, 1), (1, 1), (2, 2), (3, 2), (1000000, 2)] $ \(requested, shown) -> rendered requested trees @?= rendered shown trees
            navigation (rendered 1 trees) @?= [(Nothing, Nothing, "Page 1 of 2"), (Just "next", Just "/b/token/links?page=2", "Next")]
            navigation (rendered 2 trees) @?= [(Just "prev", Just "/b/token/links", "Previous"), (Nothing, Nothing, "Page 2 of 2")]
            map content (elements ["title"] (rendered 2 trees)) @?= ["Created links, page 2 of 2 - Eselsohr"]
            navigation (rendered 1 (take 50 trees)) @?= []
        , testCase "the presented bearer stands only in addresses, one of which leads back to the page of the holder" $ do
            let page = rendered 1 [Node (link number) [Node (link (number + 1)) []] | number <- [1, 3 .. 59]]
            Set.fromList [name | Element _ attributes _ <- allElements page, (name, text) <- attributes, "token" `Text.isInfixOf` text] @?= Set.singleton "href"
            assertBool "the bearer is visible" (not (any (Text.isInfixOf "token" . content) page))
            [attribute "href" back | back <- elements ["a"] page, content back == "Back to your page"] @?= [Just "/b/token"]
        , testCase "a page of 50 links with names of 60 characters is small" $ do
            let bearer = "v2." <> Text.replicate 22 "A" <> "." <> Text.replicate 43 "A"
                named number = (link number){linkName = Just (valid (mkLinkName (Text.replicate 60 "a"))), linkOneTime = Just Opened}
                chain = foldr (\number below -> [Node (named number) below]) []
                size = LazyByteString.length (renderLinksPage bearer 1 owner (LinkList (day 0) (concat [chain [number .. number + 3] | number <- [1, 5 .. 97]])))
            assertBool (show size <> " bytes") (size < 100000)
        , testCase "a form at each link names the links that end, and returns to the next one that remains, or to the one before" $
            forM_ ([[Node (link number) [] | number <- [1 .. amount]] | amount <- [1, 51]] <> map branches [2, 13, 17, 18, 40]) $ \trees -> do
                let ordered = concatMap subtrees trees
                forM_ (zip [0 ..] ordered) $ \(index, revoked) -> do
                    let page = renderedFor owner (index `div` 50 + 1) trees
                        number = linkId (rootLabel revoked)
                        remaining = map linkId (concatMap (concatMap toList . without number) trees)
                        next = listToMaybe (map (linkId . rootLabel) (drop (index + length revoked) ordered) <> reverse (map (linkId . rootLabel) (take index ordered)))
                    [form] <- pure [form | item <- listed page, attribute "id" item == Just (renderCapabilityId number), form <- elements ["form"] [item]]
                    [attribute "value" field | field <- elements ["input"] [form], attribute "name" field == Just "link"] @?= [Just (renderCapabilityId number)]
                    attribute "method" form @?= Just "post"
                    [(attribute "type" field, attribute "required" field, attribute "name" field) | field <- filter isShown (elements ["input"] [form])] @?= [(Just "checkbox", Just "", Nothing)]
                    Text.strip (Text.concat (map content (elements ["label"] [form]))) @?= case length revoked of
                        1 -> "Permanently revoke this link"
                        2 -> "Permanently revoke this link and the one that depends on it"
                        several -> "Permanently revoke this link and the " <> Text.show (several - 1) <> " that depend on it"
                    attribute "action" form @?= Just (maybe "/b/token/links" (\(there, place) -> addressOf (place `div` 50 + 1) <> "#" <> renderCapabilityId there) (next >>= \there -> (there,) <$> List.elemIndex there remaining))
        , testCase "each control refers to the name of its link, and at a link without a name to the deadline too, also if it has expired" $ do
            let page = renderedFor owner 1 [Node (link 1) [], Node (link 2){linkName = Nothing, linkExpiresAt = day (-1)} []]
                deadline = "It expired on 2025-12-31 at 00:00 UTC."
            [[map content (described page control) | control <- filter isShown (elements ["summary", "input", "button"] [item])] | item <- listed page]
                @?= [replicate 3 ["Link 1"], replicate 3 ["Link without a name", deadline]]
        , testCase "every identifier is unique, every reference has a target, and every field has a label" $
            forM_ [renderedFor owner, rendered] $ \page ->
                disconnected (page 1 [Node (link 1) [Node (link 2){linkName = Nothing} []], Node (link 3) []]) @?= []
        , testCase "only a holder with RevokeLinks sees forms, and what a revocation can’t take back" $ do
            let warning page = [text | text <- map content (elements ["p"] page), "Nothing can take back what someone has already read or copied." `Text.isSuffixOf` text]
            length (warning (renderedFor owner 1 (branches 2))) @?= 1
            (warning (rendered 1 (branches 2)), elements ["form", "details"] (rendered 1 (branches 2))) @?= ([], [])
        ]
  where
    owner = summaryOf (Set.fromList [minBound .. maxBound]) (WholeCollection collection) Nothing
    rendered = renderedFor (summaryOf (Set.fromList [Delegate, InspectLinks]) (WholeCollection collection) Nothing)
    renderedFor grant number trees = parsePage (LazyByteString.toStrict (renderLinksPage "token" number grant (LinkList (day 0) trees)))
    collection = valid (parseCollectionId "123e4567-e89b-42d3-a456-426614174000")
    -- Each branch has a link with two others, one of which has another one.
    branches amount = [Node (link number) [Node (link (number + 1)) [Node (link (number + 2)) []], Node (link (number + 3)) []] | number <- take amount [1, 5 ..]]
    subtrees tree = tree : concatMap subtrees (subForest tree)
    without number (Node root children) = [Node root (concatMap (without number) children) | linkId root /= number]
    addressOf number = "/b/token/links" <> (if number == (1 :: Int) then "" else "?page=" <> Text.show number)
    nameOf item = Text.concat (map content (elements ["h2"] [item]))
    count item = filter (" on it." `Text.isSuffixOf`) (map content (elements ["p"] [item]))

link :: Int -> ListedLink
link number = ListedLink (numbered number) (Just (valid (mkLinkName ("Link " <> Text.show number)))) (Set.fromList [minBound .. maxBound]) EveryArticle (day 7) Nothing Nothing

numbered :: Int -> CapabilityId
numbered number = valid (parseCapabilityId ("123e4567-e89b-42d3-a456-" <> Text.justifyRight 12 '0' (Text.show number)))

------------------------------------------------------------------------
-- Holders
------------------------------------------------------------------------

holderTests :: TestTree
holderTests =
    testGroup
        "Holders"
        [ testCase "each holder sees the links below its own, and nothing about any other" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Secret title" "https://example.com/secret" (day 0)
            let everything = ["read", "add", "title", "tags", "state", "delete", "delegate", "inspect", "revoke"]
                article = encodeUtf8 (renderArticleId target)
            tablet <- issue host (ownerToken owner) "Tablet" everything "collection"
            neighbor <- issue host (ownerToken owner) "Neighbor" ["add", "delegate", "inspect"] "collection"
            reader <- issue host tablet "Reader" ["read"] article
            club <- issue host tablet "Club" everything article
            guest <- issue host neighbor "Guest" [] article
            member <- issue host club "Member" ["read"] article
            let bearers = [ownerToken owner, tablet, neighbor, reader, club, guest, member]
                items response = listed (parsePage (exchangeBody response))
                nameAndIdentifier item = (Text.concat (map content (elements ["h2"] [item])), fromMaybe "" (attribute "id" item))

            root <- renderCapabilityId <$> ownerIdentifier owner
            links <- map nameAndIdentifier . items <$> linksPage host (ownerToken owner)
            map fst links @?= ["Neighbor", "Guest", "Tablet", "Club", "Member", "Reader"]
            forM_ [(ownerToken owner, map fst links, True), (tablet, ["Club", "Member", "Reader"], True), (neighbor, ["Guest"], False), (club, ["Member"], True)] $ \(bearer, expected, readsTitle) -> do
                response <- linksPage host bearer
                let page = exchangeBody response
                    (visible, hidden) = List.partition ((`elem` expected) . fst) links
                exchangeStatus response @?= 200
                map nameAndIdentifier (items response) @?= visible
                forM_ hidden $ \(name, identifier) -> mapM_ (assertMissing page . encodeUtf8) [name, identifier]
                forM_ (filter (/= bearer) bearers) (assertMissing page . encodeUtf8 . Text.takeWhileEnd (/= '.'))
                (if readsTitle then assertContains else assertMissing) page "Secret title"
                mapM_ (assertMissing page) [article, encodeUtf8 root]
        , testCase "a holder who can’t inspect links gets its own page, and one with an expired link the invalid-link page" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- issue host (ownerToken owner) "Neighbor" [] "collection"
            let open bearer = answerOf host (pageRequest bearer)
            open (ownerToken owner) >>= (@?= ["/b/" <> ownerToken owner <> "/links"]) . offered
            let whole = WholeCollection (collectionIdentifier owner)
                allBut permission = Set.delete permission (Set.fromList [minBound .. maxBound])
            blind <- addGrant owner 1 (allBut InspectLinks) whole later
            childless <- addGrant owner 2 (allBut Delegate) whole later
            expired <- addGrant owner 3 (Set.fromList [minBound .. maxBound]) whole (day 0)
            forM_ [blind, childless] $ \bearer -> do
                page <- open bearer
                offered page @?= []
                linksPage host bearer >>= assertSameResponse page
            unknown <- unknownBearer owner >>= open
            exchangeStatus unknown @?= 404
            linksPage host expired >>= assertSameResponse unknown
        , testCase "an entry describes a link in the words of the page that showed it" . withCollections $ \_ running -> do
            let host = running{hostClock = pure (day 0)}
            owner <- newCollection host
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Title" "https://example.com/" (day 0)
            let choices = [(permissions, scope, kind) | kind <- [[], [("one-time", "yes")], [("additions", "3")]], permissions <- ["read add title tags state delete delegate inspect revoke", "read", "add state", "delete title", "delegate", "inspect"], scope <- ["collection", encodeUtf8 (renderArticleId target)]]
                sentences page = map content (elements ["li"] page) <> [sentence | sentence <- map content (elements ["p"] page), any (`Text.isPrefixOf` sentence) ["Whoever ", "To ", "Without reading, ", "Adding "]] <> [Text.concat (drop 1 (Text.splitOn " expires " text)) | text <- map content (elements ["p"] page), " expires in " `Text.isInfixOf` text]
                newOne page = map (Text.drop (Text.length "New ") . content) (elements ["h1"] page) <> sentences page
                listedOne entry = map (Text.toLower . Text.dropWhileEnd (== ':') . content) (take 1 (elements ["p"] entry)) <> sentences entry
            shown <- forM choices $ \(permissions, scope, kind) -> newOne . parsePage . exchangeBody <$> requestLink host (ownerToken owner) (kind <> [("permission", permissions)]) scope
            entries <- listed . parsePage . exchangeBody <$> linksPage host (ownerToken owner)
            map (listedOne . childrenOf) entries @?= reverse shown
        , testCase "the address selects a page of the list, and a number outside the list the nearest one" . withCollections $ \_ host -> do
            owner <- newCollection host
            addLinks owner 60
            let page number = do
                    response <- answerOf host (pageRequest (ownerToken owner)){pathInfo = ["b", ownerToken owner, "links"], queryString = [("page", Just number)]}
                    exchangeStatus response @?= 200
                    pure (map (attribute "id") (listed (parsePage (exchangeBody response))))
            pages <- mapM page ["1", "2"]
            map length pages @?= [50, 10]
            Set.size (Set.fromList (concat pages)) @?= 60
            mapM page ["0", "-1", "nothing", "3", "100000000000000000000"] >>= (@?= map (pages !!) [0, 0, 0, 1, 1])
        , testCase "a link that can only manage others which do nothing doesn’t offer the list" . withCollections $ \_ host -> do
            owner <- newCollection host
            manager <- issue host (ownerToken owner) "Manager" ["delegate", "inspect", "revoke"] "collection"
            page <- answerOf host (pageRequest manager)
            assertContains (exchangeBody page) "This link offers no actions on this page."
            offered page @?= []
        , testCase "a list without links says so" . withCollections $ \_ host -> do
            owner <- newCollection host
            response <- linksPage host (ownerToken owner)
            exchangeStatus response @?= 200
            assertContains (exchangeBody response) "No created links."
        ]

------------------------------------------------------------------------
-- Revocations
------------------------------------------------------------------------

revocationTests :: TestTree
revocationTests =
    testGroup
        "Revocations"
        [ testCase "the owner revokes a link, and again without a difference" . withCollections $ \_ host -> do
            owner <- newCollection host
            tablet <- issue host (ownerToken owner) "Tablet" ["read", "delegate"] "collection"
            guest <- issue host tablet "Guest" ["read"] "collection"
            other <- issue host (ownerToken owner) "Other" ["read"] "collection"
            let open bearer = answerOf host (pageRequest bearer)
            unknown <- unknownBearer owner >>= open
            before <- mapM open [other, ownerToken owner]

            page <- parsePage . exchangeBody <$> linksPage host (ownerToken owner)
            [identifier] <- pure [identifier | item <- listed page, "Tablet" `elem` map content (elements ["h2"] [item]), Just identifier <- [attribute "id" item]]
            revoked <- revoke host (ownerToken owner) [("link", identifier)]
            (exchangeStatus revoked, lookup "Location" (exchangeHeaders revoked)) @?= (303, Just ("/b/" <> encodeUtf8 (ownerToken owner) <> "/links"))
            forM_ [tablet, guest] $ open >=> assertSameResponse unknown
            afterward <- mapM open [other, ownerToken owner]
            zipWithM_ assertSameResponse before afterward
            namesOf host (ownerToken owner) >>= (@?= ["Other"])

            revoke host (ownerToken owner) [("link", identifier)] >>= assertSameResponse revoked
            namesOf host (ownerToken owner) >>= (@?= ["Other"])
        , testCase "a one-time link that was opened after the list was loaded is revoked from this list" . withCollections $ \_ host -> do
            owner <- newCollection host
            [_, sent, unread] <- forM ["Usual", "Opened", "Unopened"] $ \name -> issue host (ownerToken owner) name ["read"] "collection"
            mapM_ (closeGrant owner) [sent, unread]
            unknown <- unknownBearer owner >>= answerOf host . pageRequest
            let states = map (\item -> take 2 (map content (elements ["p"] [item]))) . listed . parsePage . exchangeBody <$> linksPage host (ownerToken owner)
                usual = ["Link to the collection", "Whoever has the link can"]
                unopened = ["One-time link to the collection", "Nobody has opened the link yet."]
            links <- parsedItems <$> linksPage host (ownerToken owner)
            states >>= (@?= [unopened, unopened, usual])

            opened <- openGrant owner sent
            states >>= (@?= [unopened, ["One-time link to the collection", "Someone opened the link and got a new address"], usual]) . map (map (Text.takeWhile (/= ',')))
            answerOf host (pageRequest opened) >>= (@?= 200) . exchangeStatus
            revoke host (ownerToken owner) [("link", fromMaybe "" (lookup "Opened" links))] >>= (@?= 303) . exchangeStatus
            forM_ [sent, opened] $ answerOf host . pageRequest >=> assertSameResponse unknown
            namesOf host (ownerToken owner) >>= (@?= ["Unopened", "Usual"])
        , testCase "a holder revokes nothing but links below its own" . withCollections $ \_ host -> do
            owner <- newCollection host
            tablet <- issue host (ownerToken owner) "Tablet" everything "collection"
            _ <- issue host (ownerToken owner) "Neighbor" [] "collection"
            _ <- issue host tablet "Guest" [] "collection"
            blind <- issue host tablet "Blind" ["read", "delegate", "inspect"] "collection"
            _ <- issue host blind "Below" [] "collection"
            unknown <- unknownBearer owner >>= linksPage host
            identifiers <- parsedItems <$> linksPage host (ownerToken owner)
            root <- renderCapabilityId <$> ownerIdentifier owner
            let named name = fromMaybe "" (lookup name identifiers)
                missing = "123e4567-e89b-42d3-a456-426614174099"
            shown <- mapM (linksPage host) [tablet, blind]
            map (length . elements ["form"] . parsePage . exchangeBody) shown @?= [3, 0]
            before <- storedGrants owner
            forM_ ([(tablet, target) | target <- [named "Tablet", named "Neighbor", root]] <> [(ownerToken owner, root)] <> [(blind, target) | target <- [named "Below", named "Guest", root, missing]]) $ \(bearer, target) ->
                revoke host bearer [("link", target)] >>= assertSameResponse unknown
            holdWriteLock owner (revoke host blind [("link", named "Below")] >>= assertSameResponse unknown)
            storedGrants owner >>= (@?= before)
            revoke host tablet [("link", named "Blind")] >>= (@?= 303) . exchangeStatus
            namesOf host (ownerToken owner) >>= (@?= ["Neighbor", "Tablet", "Guest"])
        , testCase "a malformed form gives 400 and revokes nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- issue host (ownerToken owner) "Tablet" [] "collection"
            [(_, identifier)] <- parsedItems <$> linksPage host (ownerToken owner)
            before <- storedGrants owner
            forM_ [[], [("link", "")], [("link", Text.toUpper identifier)], [("link", identifier), ("link", identifier)], [("article", identifier)]] $ \fields ->
                revoke host (ownerToken owner) fields >>= (@?= (fields, 400)) . (fields,) . exchangeStatus
            storedGrants owner >>= (@?= before)
        , testCase "the redirect leads to the page of the list, also for a holder who can’t see it" . withCollections $ \_ host -> do
            owner <- newCollection host
            blind <- issue host (ownerToken owner) "Blind" ["delegate", "revoke"] "collection"
            forM_ [blind, ownerToken owner] $ \bearer -> do
                request <- formRequest bearer "links" "link=123e4567-e89b-42d3-a456-426614174099&page=7"
                response <- answerOf host request{queryString = [("all", Nothing), ("page", Just "3"), ("goto", Just "https://evil.example")]}
                (exchangeStatus response, lookup "Location" (exchangeHeaders response)) @?= (303, Just ("/b/" <> encodeUtf8 bearer <> "/links?page=3"))
        , testCase "a busy collection gives 503 and keeps the link" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- issue host (ownerToken owner) "Tablet" [] "collection"
            links <- parsedItems <$> linksPage host (ownerToken owner)
            busy <- holdWriteLock owner (revoke host (ownerToken owner) [("link", identifier) | (_, identifier) <- links])
            exchangeStatus busy @?= 503
            namesOf host (ownerToken owner) >>= (@?= ["Tablet"])
        , testCase "the owner makes room for another link" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- issue host (ownerToken owner) "Oldest" [] "collection"
            links <- parsedItems <$> linksPage host (ownerToken owner)
            addLinks owner 998
            let another = formRequest (ownerToken owner) "link" "scope=collection&days=7&name=Newest" >>= answerOf host
            full <- another
            exchangeStatus full @?= 409
            revoke host (ownerToken owner) [("link", identifier) | (_, identifier) <- links] >>= (@?= 303) . exchangeStatus
            another >>= (@?= 200) . exchangeStatus
        ]
  where
    everything = ["read", "add", "title", "tags", "state", "delete", "delegate", "inspect", "revoke"]
    namesOf host bearer = map fst . parsedItems <$> linksPage host bearer
    parsedItems response = [(Text.concat (map content (elements ["h2"] [item])), identifier) | item <- listed (parsePage (exchangeBody response)), Just identifier <- [attribute "id" item]]

revoke :: CollectionHost -> Text -> [(ByteString, Text)] -> IO Exchange
revoke host bearer fields = formRequest bearer "links" (renderSimpleQuery False (map (fmap encodeUtf8) fields)) >>= answerOf host

linksPage :: CollectionHost -> Text -> IO Exchange
linksPage host bearer = answerOf host (pageRequest bearer){pathInfo = ["b", bearer, "links"]}

issue :: CollectionHost -> Text -> ByteString -> [ByteString] -> ByteString -> IO Text
issue host bearer name permissions scope = do
    response <- requestLink host bearer (("name", name) : map ("permission",) permissions) scope
    case Text.breakOnAll "https://eselsohr.example/b/" (decodeUtf8 (exchangeBody response)) of
        (_, found) : _ -> pure (Text.takeWhile (/= '"') (Text.drop (Text.length "https://eselsohr.example/b/") found))
        [] -> assertFailure "no link was issued"

requestLink :: CollectionHost -> Text -> [(ByteString, ByteString)] -> ByteString -> IO Exchange
requestLink host bearer fields scope = formRequest bearer "link" (renderSimpleQuery False (fields <> [("scope", scope), ("days", "7")])) >>= answerOf host

offered :: Exchange -> [Text]
offered = filter ("/links" `Text.isSuffixOf`) . mapMaybe (attribute "href") . elements ["a"] . parsePage . exchangeBody

childrenOf :: Node -> [Node]
childrenOf = \case
    Element _ _ children -> children
    Content _ -> []

-- | The listed links, without the items of the lists inside them.
listed :: [Node] -> [Node]
listed page = [item | item <- elements ["li"] page, isJust (attribute "id" item)]
