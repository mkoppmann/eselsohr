{- |
Module      : LinksPageTests
Description : Tests of the page that lists the links below the presented one

The pure tests render invented trees and read the pages as trees of elements.
The other tests compare what each holder sees and can revoke.
No page may contain a bearer except the presented one, or anything about the presented link, one above, or one beside it.
-}
module LinksPageTests (linksPageTests) where

import Assertions (valid)
import Control.Monad (forM, forM_, zipWithM_, (>=>))
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Foldable (toList)
import Data.List qualified as List
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Tree (Tree (..))
import Eselsohr.Article (mkTitle)
import Eselsohr.Capability (OneTime (..), Permission (..), Scope (..))
import Eselsohr.Id (CapabilityId, parseCapabilityId, renderCapabilityId)
import Eselsohr.Link (mkLinkName)
import Eselsohr.Store (LinkList (..), LinkTarget (..), ListedLink (..))
import Eselsohr.Web.LinksPage (renderLinksPage)
import Faults
import Holders
import Markup
import RenderedPages
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import WebFixtures
import Prelude hiding (until)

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
            [(nameOf item, contents ["a"] [item], count item) | item <- listed page]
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
                single = (once Unopened){linkPermissions = Set.singleton ReadArticles, linkTarget = SingleArticle Nothing}
                trees = [Node each [] | each <- [once Unopened, once Opened, expired (once Unopened), expired (once Opened), single, single{linkTarget = SingleArticle (Just (valid (mkTitle "Title")))}]]
                sentences page = [takeWhile (not . Text.isPrefixOf "It expire") (contents ["p"] [item]) | item <- listed page]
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
                    Text.strip (Text.concat (contents ["label"] [form])) @?= case length revoked of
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
            let warning page = [text | text <- contents ["p"] page, "Nothing can take back what someone has already read or copied." `Text.isSuffixOf` text]
            length (warning (renderedFor owner 1 (branches 2))) @?= 1
            (warning (rendered 1 (branches 2)), elements ["form", "details"] (rendered 1 (branches 2))) @?= ([], [])
        ]
  where
    owner = summaryOf (Set.fromList [minBound .. maxBound]) WholeCollection Nothing
    rendered = renderedFor (summaryOf (Set.fromList [Delegate, InspectLinks]) WholeCollection Nothing)
    renderedFor grant number trees = parsePage (LazyByteString.toStrict (renderLinksPage "token" number grant (LinkList (day 0) trees)))
    -- Each branch has a link with two others, one of which has another one.
    branches amount = [Node (link number) [Node (link (number + 1)) [Node (link (number + 2)) []], Node (link (number + 3)) []] | number <- take amount [1, 5 ..]]
    subtrees tree = tree : concatMap subtrees (subForest tree)
    without number (Node root children) = [Node root (concatMap (without number) children) | linkId root /= number]
    addressOf number = "/b/token/links" <> (if number == (1 :: Int) then "" else "?page=" <> Text.show number)
    nameOf item = Text.concat (contents ["h2"] [item])
    count item = filter (" on it." `Text.isSuffixOf`) (contents ["p"] [item])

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
        [ testCase "each holder sees the links below its own, and nothing about any other" . withOwner $ \owner -> do
            let secret = article 1 "Secret title"
                about chosen = (permitting chosen){onlyFor = Just secret}
            store owner [secret]
            tablet <- addLink owner (called "Tablet" (permitting everything))
            neighbor <- addLink owner (called "Neighbor" (permitting [AddArticles, Delegate, InspectLinks]))
            reader <- addLink tablet (called "Reader" (about [ReadArticles]))
            club <- addLink tablet (called "Club" (about everything))
            guest <- addLink neighbor (called "Guest" (about []))
            member <- addLink club (called "Member" (about [ReadArticles]))

            root <- linkOf owner
            links <- entries <$> openAt owner "/links"
            map fst links @?= ["Neighbor", "Guest", "Tablet", "Club", "Member", "Reader"]
            forM_ [(owner, map fst links, contains), (tablet, ["Club", "Member", "Reader"], contains), (neighbor, ["Guest"], lacks), (club, ["Member"], contains)] $ \(holder, expected, containsOrLacks) -> do
                response <- openAt holder "/links"
                let (visible, hidden) = List.partition ((`elem` expected) . fst) links
                assertStatus 200 response
                entries response @?= visible
                response `containsOrLacks` ["Secret title"]
                response `lacks` concat [[name', identifier] | (name', identifier) <- hidden]
                response `lacks` [secretOf other | other <- [owner, tablet, neighbor, reader, club, guest, member], bearerOf other /= bearerOf holder]
                response `lacks` [identifierOf secret, root]
        , testCase "a holder who can’t inspect links gets its own page, and one with an expired link is denied" . withOwner $ \owner -> do
            _ <- addLink owner (permitting [])
            open owner >>= (@?= ["/b/" <> bearerOf owner <> "/links"]) . offered
            forM_ [InspectLinks, Delegate] $ \missing -> do
                holder <- addLink owner (permitting (allBut [missing]))
                own <- open holder
                assertStatus 200 own
                offered own @?= []
                openAt holder "/links" >>= assertSameResponse own
            expired <- addLink owner (permitting everything){until = day 0}
            openAt expired "/links" >>= assertDenied
        , testCase "an entry describes a link in the words of the page that showed it" . withOwner $ \present -> do
            let owner = present `at` day 0
                target = article 1 "Title"
                kinds = [[], [("one-time", "yes")], [("additions", "3")]]
                choices = ["read add title tags state delete delegate inspect revoke", "read", "add state", "delete title", "delegate", "inspect"]
                sentences page = contents ["li"] page <> filter isPermission (contents ["p"] page) <> [Text.concat (drop 1 (Text.splitOn " expires " text)) | text <- contents ["p"] page, " expires in " `Text.isInfixOf` text]
                isPermission sentence = any (`Text.isPrefixOf` sentence) ["Whoever ", "To ", "Without reading, ", "Adding "]
                newOne page = map (Text.drop (Text.length "New ")) (contents ["h1"] page) <> sentences page
                listedOne entry = map (Text.toLower . Text.dropWhileEnd (== ':')) (take 1 (contents ["p"] entry)) <> sentences entry
            store owner [target]
            shown <- forM [(kind, chosen, scope) | kind <- kinds, chosen <- choices, scope <- ["collection", identifierOf target]] $ \(kind, chosen, scope) ->
                newOne . pageOf <$> submit owner "link" (kind <> [("permission", chosen), ("scope", scope), ("days", "7")])
            list <- listed . pageOf <$> openAt owner "/links"
            map (listedOne . childrenOf) list @?= reverse shown
        , testCase "the address selects a page of the list, and a number outside the list the nearest one" . withOwner $ \owner -> do
            _ <- addLinks owner (replicate 60 (permitting []))
            let page number = do
                    response <- openAt owner ("/links?page=" <> number)
                    assertStatus 200 response
                    pure (map (attribute "id") (listed (pageOf response)))
            pages <- mapM page ["1", "2"]
            map length pages @?= [50, 10]
            Set.size (Set.fromList (concat pages)) @?= 60
            mapM page ["0", "-1", "nothing", "3", "100000000000000000000"] >>= (@?= map (pages !!) [0, 0, 0, 1, 1])
        , testCase "a link that can only manage others which do nothing doesn’t offer the list" . withOwner $ \owner -> do
            page <- addLink owner (permitting [Delegate, InspectLinks, RevokeLinks]) >>= open
            page `contains` ["This link offers no actions on this page."]
            offered page @?= []
        , testCase "a list without links says so" . withOwner $ \owner -> do
            response <- openAt owner "/links"
            assertStatus 200 response
            response `contains` ["No created links."]
        ]

------------------------------------------------------------------------
-- Revocations
------------------------------------------------------------------------

revocationTests :: TestTree
revocationTests =
    testGroup
        "Revocations"
        [ testCase "the owner revokes a link, and again without a difference" . withOwner $ \owner -> do
            tablet <- addLink owner (called "Tablet" (permitting [ReadArticles, Delegate]))
            guest <- addLink tablet (called "Guest" (permitting [ReadArticles]))
            other <- addLink owner (called "Other" (permitting [ReadArticles]))
            before <- mapM open [other, owner]

            identifier <- linkOf tablet
            openAt owner "/links" >>= (@?= Just identifier) . lookup "Tablet" . entries
            submit owner "links" [("link", identifier)] >>= assertRedirect ("/b/" <> bearerOf owner <> "/links")
            forM_ [tablet, guest] $ open >=> assertDenied
            mapM open [other, owner] >>= zipWithM_ assertSameResponse before
            listedNames owner >>= (@?= ["Other"])

            submit owner "links" [("link", identifier)] >>= assertRedirect ("/b/" <> bearerOf owner <> "/links")
            listedNames owner >>= (@?= ["Other"])
        , testCase "a one-time link that was opened after the list was loaded is revoked from this list" . withOwner $ \owner -> do
            _ <- addLink owner (called "Usual" (permitting [ReadArticles]))
            sent <- addLink owner (unopened (called "Opened" (permitting [ReadArticles])))
            _ <- addLink owner (unopened (called "Unopened" (permitting [ReadArticles])))
            let states = map (map (Text.takeWhile (/= ',')) . take 2 . contents ["p"] . pure) . listed . pageOf <$> openAt owner "/links"
                usual = ["Link to the collection", "Whoever has the link can"]
                waiting = ["One-time link to the collection", "Nobody has opened the link yet."]
            identifier <- linkOf sent
            states >>= (@?= [waiting, waiting, usual])

            opened <- openLink sent
            states >>= (@?= [waiting, ["One-time link to the collection", "Someone opened the link and got a new address"], usual])
            open opened >>= assertStatus 200
            submit owner "links" [("link", identifier)] >>= assertStatus 303
            forM_ [sent, opened] $ open >=> assertDenied
            listedNames owner >>= (@?= ["Unopened", "Usual"])
        , testCase "a holder revokes nothing but links below its own" . withOwner $ \owner -> do
            tablet <- addLink owner (called "Tablet" (permitting everything))
            neighbor <- addLink owner (called "Neighbor" (permitting []))
            guest <- addLink tablet (called "Guest" (permitting []))
            blind <- addLink tablet (called "Blind" (permitting [ReadArticles, Delegate, InspectLinks]))
            below <- addLink blind (called "Below" (permitting []))
            forM_ [(tablet, 3), (blind, 0)] $ \(holder, forms) -> openAt holder "/links" >>= (@?= forms) . length . elements ["form"] . pageOf

            let revoke holder target = linkOf target >>= \identifier -> submit holder "links" [("link", identifier)]
            unchanged owner $ do
                forM_ [(owner, owner), (tablet, owner), (tablet, tablet), (tablet, neighbor), (blind, owner), (blind, guest), (blind, below)] $ \(holder, target) ->
                    revoke holder target >>= assertDenied
                submit blind "links" [("link", missingLink)] >>= assertDenied
                holdWriteLock owner (submit blind "links" [("link", missingLink)]) >>= assertDenied
            revoke tablet blind >>= assertStatus 303
            listedNames owner >>= (@?= ["Neighbor", "Tablet", "Guest"])
        , testCase "a malformed form revokes nothing" . withOwner $ \owner -> do
            identifier <- addLink owner (permitting []) >>= linkOf
            unchanged owner . forM_ [[], [("link", "")], [("link", Text.toUpper identifier)], [("link", identifier), ("link", identifier)], [("article", identifier)]] $ \fields ->
                submit owner "links" fields >>= (@?= (fields, 400)) . (fields,) . exchangeStatus
        , testCase "the redirect leads to the page of the list, also for a holder who can’t see it" . withOwner $ \owner -> do
            blind <- addLink owner (permitting [Delegate, RevokeLinks])
            forM_ [blind, owner] $ \holder ->
                submit holder "links?all&page=3&goto=https://evil.example" [("link", missingLink), ("page", "7")] >>= assertRedirect ("/b/" <> bearerOf holder <> "/links?page=3")
        , testCase "a busy collection keeps the link" . withOwner $ \owner -> do
            identifier <- addLink owner (permitting []) >>= linkOf
            unchanged owner (holdWriteLock owner (submit owner "links" [("link", identifier)]) >>= assertBusy)
        , testCase "the owner makes room for another link" . withOwner $ \owner -> do
            oldest <- addLink owner (permitting []) >>= linkOf
            _ <- addLinks owner (replicate 998 (permitting []))
            let another = submit owner "link" [("scope", "collection"), ("days", "7")]
            another >>= assertStatus 409
            submit owner "links" [("link", oldest)] >>= assertStatus 303
            another >>= assertStatus 200
        ]
  where
    listedNames holder = map fst . entries <$> openAt holder "/links"
    missingLink = "123e4567-e89b-42d3-a456-426614174099"

-- | The name and the identifier of each listed link.
entries :: Exchange -> [(Text, Text)]
entries response = [(Text.concat (contents ["h2"] [item]), identifier) | item <- listed (pageOf response), Just identifier <- [attribute "id" item]]

offered :: Exchange -> [Text]
offered = filter ("/links" `Text.isSuffixOf`) . mapMaybe (attribute "href") . elements ["a"] . pageOf

childrenOf :: Node -> [Node]
childrenOf = \case
    Element _ _ children -> children
    Content _ -> []

-- | The listed links, without the items of the lists inside them.
listed :: [Node] -> [Node]
listed page = [item | item <- elements ["li"] page, isJust (attribute "id" item)]
