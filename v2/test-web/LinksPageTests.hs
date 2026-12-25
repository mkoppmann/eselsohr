{- |
Module      : LinksPageTests
Description : Tests of the page that lists the links below the presented one

The pure tests render invented trees and read the pages as trees of elements: every link stands on exactly one page, before those created with it, and a reference to another link leads to its place.
One of them limits the size of a page.

The other tests create links through the application, as a holder does, and compare what each holder sees.
No page may contain a bearer except the presented one, or anything about the presented link, one above, or one beside it.
-}
module LinksPageTests (linksPageTests) where

import Control.Monad (forM, forM_)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Foldable (toList)
import Data.List qualified as List
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Tree (Tree (..))
import Eselsohr.Article (mkTitle)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Id (CapabilityId, parseCapabilityId, renderArticleId, renderCapabilityId)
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
linksPageTests = testGroup "List of links" [renderedTests, holderTests]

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
                @?= [ ["Link 1", "Link to the collection", "Whoever has the link can", "read all articles, also those added later", "It expires in 7 days, on 2026-01-08 at 00:00 UTC."]
                    , ["Link 1", "Link to one article:", "<b>Title</b>", "Whoever has the link can", "read the article", "It expires in 1 day, on 2026-01-02 at 00:00 UTC."]
                    , ["Link 1", "Link to one article", "Whoever had the link could", "read the article", "It expired on 2026-01-01 at 00:00 UTC."]
                    , ["Link without a name", "Link to the collection", "Whoever had the link could do nothing with it.", "It expired on 2025-12-31 at 00:00 UTC."]
                    , ["Link 1", "Link to the collection", "Whoever has the link can", "add articles", "To change titles, the link also has to allow reading.", "It expires in 7 days, on 2026-01-08 at 00:00 UTC."]
                    ]
        , testCase "every element with a name or a title has an unknown language and direction, and a block of its own" $ do
            let named = (link 1){linkName = Just (valid (mkLinkName "<i>Name</i> \x202e")), linkTarget = SingleArticle (Just (valid (mkTitle "Title")))}
                page = rendered 1 [Node named [Node (link 2) []]]
            [(name, attribute "lang" element, attribute "dir" element, [block | Element block _ _ <- take 1 around]) | (element@(Element name _ _), around) <- withAncestors page, attribute "dir" element == Just "auto" && content element /= "Link 2"]
                @?= [("h2", Just "", Just "auto", ["li"]), ("p", Just "", Just "auto", ["li"]), ("a", Just "", Just "auto", ["p"])]
            length [() | element <- allElements page, Element _ _ [Content text] <- [element], text `elem` ["<i>Name</i> \x202e", "Title"]] @?= 3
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
                named number = (link number){linkName = Just (valid (mkLinkName (Text.replicate 60 "a")))}
                chain = foldr (\number below -> [Node (named number) below]) []
                size = LazyByteString.length (renderLinksPage bearer 1 (LinkList (day 0) (concat [chain [number .. number + 3] | number <- [1, 5 .. 97]])))
            assertBool (show size <> " bytes") (size < 100000)
        ]
  where
    rendered number trees = parsePage (LazyByteString.toStrict (renderLinksPage "token" number (LinkList (day 0) trees)))
    addressOf number = "/b/token/links" <> (if number == (1 :: Int) then "" else "?page=" <> Text.show number)
    nameOf item = Text.concat (map content (elements ["h2"] [item]))
    count item = filter (" on it." `Text.isSuffixOf`) (map content (elements ["p"] [item]))

link :: Int -> ListedLink
link number = ListedLink (numbered number) (Just (valid (mkLinkName ("Link " <> Text.show number)))) (Set.fromList [minBound .. maxBound]) EveryArticle (day 7)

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
            let everything = ["read", "add", "title", "state", "delete", "delegate", "inspect", "revoke"]
                article = encodeUtf8 (renderArticleId target)
            tablet <- issue host (ownerToken owner) "Tablet" everything "collection"
            neighbor <- issue host (ownerToken owner) "Neighbor" ["delegate", "inspect"] "collection"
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
            let open bearer = runApplication (application ignoreMessages host) (pageRequest bearer)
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
            let choices = [(permissions, scope) | permissions <- ["read add title state delete delegate inspect revoke", "read", "add state", "delete title", "delegate", "inspect"], scope <- ["collection", encodeUtf8 (renderArticleId target)]]
                sentences page = map content (elements ["li"] page) <> [sentence | sentence <- map content (elements ["p"] page), any (`Text.isPrefixOf` sentence) ["Whoever has", "To ", "Deleting"]] <> [Text.concat (drop 1 (Text.splitOn " expires " text)) | text <- map content (elements ["p"] page), " expires in " `Text.isInfixOf` text]
            shown <- forM choices $ \(permissions, scope) -> sentences . parsePage . exchangeBody <$> requestLink host (ownerToken owner) "" [permissions] scope
            entries <- listed . parsePage . exchangeBody <$> linksPage host (ownerToken owner)
            map (sentences . childrenOf) entries @?= reverse shown
        , testCase "the address selects a page of the list, and a number outside the list the nearest one" . withCollections $ \_ host -> do
            owner <- newCollection host
            addLinks owner 60
            let page number = do
                    response <- runApplication (application ignoreMessages host) (pageRequest (ownerToken owner)){pathInfo = ["b", ownerToken owner, "links"], queryString = [("page", Just number)]}
                    exchangeStatus response @?= 200
                    pure (map (attribute "id") (listed (parsePage (exchangeBody response))))
            pages <- mapM page ["1", "2"]
            map length pages @?= [50, 10]
            Set.size (Set.fromList (concat pages)) @?= 60
            mapM page ["0", "-1", "nothing", "3", "100000000000000000000"] >>= (@?= map (pages !!) [0, 0, 0, 1, 1])
        , testCase "a link that can only manage others which do nothing doesn’t offer the list" . withCollections $ \_ host -> do
            owner <- newCollection host
            manager <- issue host (ownerToken owner) "Manager" ["delegate", "inspect", "revoke"] "collection"
            page <- runApplication (application ignoreMessages host) (pageRequest manager)
            assertContains (exchangeBody page) "This link offers no actions on this page."
            offered page @?= []
        , testCase "a list without links says so" . withCollections $ \_ host -> do
            owner <- newCollection host
            response <- linksPage host (ownerToken owner)
            exchangeStatus response @?= 200
            assertContains (exchangeBody response) "No created links."
        ]

linksPage :: CollectionHost -> Text -> IO Exchange
linksPage host bearer = runApplication (application ignoreMessages host) (pageRequest bearer){pathInfo = ["b", bearer, "links"]}

-- | Issue a link through the application and return its bearer.
issue :: CollectionHost -> Text -> ByteString -> [ByteString] -> ByteString -> IO Text
issue host bearer name permissions scope = do
    response <- requestLink host bearer name permissions scope
    case Text.breakOnAll "https://eselsohr.example/b/" (decodeUtf8 (exchangeBody response)) of
        (_, found) : _ -> pure (Text.takeWhile (/= '"') (Text.drop (Text.length "https://eselsohr.example/b/") found))
        [] -> assertFailure "no link was issued"

requestLink :: CollectionHost -> Text -> ByteString -> [ByteString] -> ByteString -> IO Exchange
requestLink host bearer name permissions scope = formRequest bearer "link" (renderSimpleQuery False fields) >>= runApplication (application ignoreMessages host)
  where
    fields = [("permission", permission) | permission <- permissions] <> [("scope", scope), ("days", "7"), ("name", name)]

-- | The addresses of the list on a page.
offered :: Exchange -> [Text]
offered = filter ("/links" `Text.isSuffixOf`) . mapMaybe (attribute "href") . elements ["a"] . parsePage . exchangeBody

childrenOf :: Node -> [Node]
childrenOf = \case
    Element _ _ children -> children
    Content _ -> []

-- | The listed links, without the items of the lists inside them.
listed :: [Node] -> [Node]
listed page = [item | item <- elements ["li"] page, isJust (attribute "id" item)]
