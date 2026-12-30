{- |
Module      : FlowTests
Description : Whole flows through the forms that the pages offer

Each flow starts at a bearer URL and behaves like a browser without scripts: it takes every other request from the page it has received, and continues at the article that the fragment of a form’s action names.
The flows know no route, query, or hidden field, so they fail if a page and the route of its form or link disagree.
-}
module FlowTests (flowTests) where

import Control.Monad (forM, forM_)
import Data.ByteString (ByteString)
import Data.List (find, nub, sort)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Eselsohr.Article (ArticleState (..), setReadState)
import Eselsohr.Capability (Permission (..))
import Holders (Holder (..), Link (..), addLink, anotherOwner, article, at, permitting, respond, store, tagged, unchanged, unopened, withOwner)
import Markup
import Network.HTTP.Types (decodePath, renderSimpleQuery)
import Network.Wai (Request, defaultRequest, pathInfo, queryString, requestHeaders)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import WebFixtures (Exchange (..), day, formRequest, numberedArticle, uploadOf, uploadType)
import Prelude hiding (until)

flowTests :: TestTree
flowTests =
    testGroup
        "Flows"
        [ testCase "the owner adds, renames, reads, and deletes an article" . withOwner $ \owner -> do
            added <- ownPage owner >>= submit owner "Add" [("url", "https://example.com/a?b=1&c=2"), ("title", "\"First\" & <only>")]
            links added @?= [("https://example.com/a?b=1&c=2", "\"First\" & <only>")]
            renamed <- submit owner "Save" [("title", "Second"), ("tags", "Haskell, reading  list,,haskell")] added
            links renamed @?= [("https://example.com/a?b=1&c=2", "Second")]
            map content (elements ["bdi"] renamed) @?= ["haskell", "reading list"]
            read' <- submit owner "Mark as read" [] renamed
            links read' @?= []
            unread <- follow owner "All (1)" read' >>= submit owner "Mark as unread" []
            map formButton (forms unread) @?= ["Add", "Share this collection", "Search", "Mark as read", "Share", "Save", "Delete"]
            map content (elements ["bdi"] unread) @?= ["haskell", "reading list"]
            untagged <- submit owner "Save" [("tags", "")] unread
            (links untagged, elements ["bdi"] untagged) @?= (links renamed, [])

            deleted <- submit owner "Delete" [] unread
            links deleted @?= []
            map formButton (forms deleted) @?= ["Add", "Share this collection"]
        , testCase "a holder deletes an article that it can’t see" . withOwner $ \owner -> do
            store owner [target, other]
            holder <- addLink owner (permitting [DeleteArticles]){onlyFor = Just target}

            notice <- ownPage holder >>= submit holder "Delete" []
            assertBool "no deletion notice" (any (("The article was deleted." `Text.isInfixOf`) . content) notice)
            remaining <- ownPage owner
            links remaining @?= [("https://example.com/2", "Other")]
        , testCase "the owner deletes the collection, and needs a confirmation for it" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 60])
            shared <- ownPage owner >>= send owner "Share this collection" [] >>= send owner "Create link" [] >>= newLink
            deletion <- ownPage owner >>= follow owner "Older" >>= follow owner "Delete this collection"

            back <- follow owner "Back to your page" deletion
            shownPage back @?= ["Page 1 of 2"]
            (_, unconfirmed) <- submitExpecting 422 owner "Delete collection" [] deletion
            _ <- open owner shared
            receipt <- submit owner "Delete collection" [("confirm", "yes")] unconfirmed
            map content (elements ["h1"] receipt) @?= ["Collection deleted"]
            mapM_ (assertInvalid owner) ["/b/" <> bearerOf owner, shared]
        , testCase "a recipient opens a one-time link, marks an article as read at the new address, and finds nothing at the old one" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 2])
            recipient <- addLink owner (unopened (permitting [ReadArticles, ChangeReadState, Delegate]))

            opened <- ownPage recipient >>= submit recipient "Open the link" []
            [content notice | notice <- elements ["p"] opened, attribute "class" notice == Just "notice"] @?= ["Keep the address of this page, for example as a bookmark. It works for everyone who has it, but the one-time link no longer does."]
            read' <- listed "Article 2" opened >>= submit recipient "Mark as read" []
            (map snd (links read'), filter ((== Just "notice") . attribute "class") (elements ["p"] read')) @?= (["Article 1"], [])
            shared <- send recipient "Share this collection" [] read' >>= send recipient "Create link" [] >>= newLink
            _ <- open recipient shared
            assertInvalid recipient ("/b/" <> bearerOf recipient)
        , testCase "a reader goes through all pages of a collection and back" . withOwner $ \owner -> do
            reader <- addLink owner (permitting [ReadArticles])
            store owner [setReadState (if even number then Read else Unread) (numberedArticle number) | number <- [1 .. 120]]
            let titles numbers = ["Article " <> Text.show number | number <- numbers :: [Int]]

            unread <- ownPage reader >>= pagesToward reader "Older"
            map (map snd . links) unread @?= [titles [119, 117 .. 21], titles [19, 17 .. 1]]
            everything <- follow reader "All (120)" (last unread) >>= pagesToward reader "Older"
            map (map snd . links) everything @?= [titles [120, 119 .. 71], titles [70, 69 .. 21], titles [20, 19 .. 1]]
            back <- pagesToward reader "Newer" (last everything)
            back @?= reverse everything
        , testCase "the owner works through the second page of the unread list" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 120])
            start <- ownPage owner >>= follow owner "Older"

            (first', afterFirst) <- listed "Article 50" start >>= submitAt owner "Mark as read" []
            (first', shownPage afterFirst) @?= (Just "Article 49", ["Page 2 of 3"])
            (second', afterSecond) <- listed "Article 49" afterFirst >>= submitAt owner "Mark as read" []
            (second', shownPage afterSecond) @?= (Just "Article 48", ["Page 2 of 3"])
            (renamed, afterTitle) <- listed "Article 48" afterSecond >>= submitAt owner "Save" [("title", "Renamed")]
            (renamed, shownPage afterTitle) @?= (Just "Renamed", ["Page 2 of 3"])
            (deleted, afterDeletion) <- listed "Renamed" afterTitle >>= submitAt owner "Delete" []
            (deleted, shownPage afterDeletion) @?= (Just "Article 47", ["Page 2 of 3"])
            map snd (links afterDeletion) @?= ["Article " <> Text.show number | number <- [70, 69 .. 51] <> [47, 46 .. 18 :: Int]]

            (added, afterAddition) <- submitAt owner "Add" [("url", "https://example.com/new"), ("title", "New")] afterDeletion
            (added, shownPage afterAddition, take 1 (links afterAddition)) @?= (Nothing, ["Page 1 of 3"], [("https://example.com/new", "New")])
        , testCase "the owner works through the articles with a tag, and leaves them with an addition" . withOwner $ \owner -> do
            store owner [(if even number then tagged "c++ & co#1, science" else id) (numberedArticle number) | number <- [1 .. 120]]
            let titleOf = map content . elements ["title"]
            filtered <- ownPage owner >>= follow owner "Older" >>= send owner "Search" [("tag", "c++ & co#1")]
            titleOf filtered @?= ["Unread articles, page 1 of 2, tag c++ & co#1 - Eselsohr"]
            start <- follow owner "Older" filtered
            (titleOf start, map snd (links start)) @?= (["Unread articles, page 2 of 2, tag c++ & co#1 - Eselsohr"], ["Article " <> Text.show number | number <- [20, 18 .. 2 :: Int]])

            (read', afterRead) <- listed "Article 16" start >>= submitAt owner "Mark as read" []
            (read', titleOf afterRead) @?= (Just "Article 14", titleOf start)
            (removed, afterRemoval) <- listed "Article 14" afterRead >>= submitAt owner "Save" [("tags", "science")]
            (removed, titleOf afterRemoval, map snd (links afterRemoval)) @?= (Nothing, titleOf start, ["Article " <> Text.show number | number <- [20, 18] <> [12, 10 .. 2 :: Int]])
            (place, rejected) <- listed "Article 12" afterRemoval >>= submitExpecting 422 owner "Save" [("title", "")]
            (place, titleOf rejected) @?= (Just "Article 12", ["Not saved: Unread articles, page 2 of 2, tag c++ & co#1 - Eselsohr"])
            shared <- shareArticle owner "Article 12" afterRemoval >>= send owner "Create link" [] >>= follow owner "Back to your page"
            titleOf shared @?= titleOf start

            everything <- follow owner "All (59)" shared
            titleOf everything @?= ["All articles, page 1 of 2, tag c++ & co#1 - Eselsohr"]
            (_, invalid) <- submitExpecting 422 owner "Add" [("url", "invalid"), ("title", "New")] everything
            titleOf invalid @?= ["Not saved: All articles, page 1 of 2, tag c++ & co#1 - Eselsohr"]
            unfiltered <- follow owner "Older" everything >>= follow owner "Clear the search"
            titleOf unfiltered @?= ["All articles, page 1 of 3 - Eselsohr"]
            added <- submit owner "Add" [("url", "https://example.com/new"), ("title", "New")] everything
            (titleOf added, take 1 (links added)) @?= (["All articles, page 1 of 3 - Eselsohr"], [("https://example.com/new", "New")])
        , testCase "a reader searches within a tag, works through what it finds, and clears the search" . withOwner $ \owner -> do
            let title :: Int -> Text
                title number = (if number > 20 then "Über 100% & <b>#" else "Other ") <> Text.show number
            store owner [(if number <= 90 then tagged "early" else id) (article number (title number)) | number <- [1 .. 120]]
            let titleOf = map content . elements ["title"]
                shown page = map snd (links page)
                fields page = [value "value" field | field <- elements ["input"] page, attribute "type" field == Just "search"] <> [content option | option <- elements ["option"] page, isJust (attribute "selected" option)]
            found <- ownPage owner >>= follow owner "All (120)" >>= send owner "Search" [("search", " über  100% & <B>#")]
            (titleOf found, fields found, shown found) @?= (["All articles, page 1 of 2, search über 100% & <B># - Eselsohr"], ["über 100% & <B>#"], map title [120, 119 .. 71])
            both <- send owner "Search" [("tag", "early")] found >>= follow owner "Older"
            (titleOf both, fields both, shown both) @?= (["All articles, page 2 of 2, search über 100% & <B>#, tag early - Eselsohr"], ["über 100% & <B>#", "early"], map title [40, 39 .. 21])

            (read', afterRead) <- listed (title 36) both >>= submitAt owner "Mark as read" []
            (read', titleOf afterRead) @?= (Just (title 36), titleOf both)
            (renamed, afterRename) <- listed (title 30) afterRead >>= submitAt owner "Save" [("title", "Renamed")]
            (renamed, titleOf afterRename, shown afterRename) @?= (Nothing, titleOf both, map title ([40, 39 .. 31] <> [29, 28 .. 21]))
            (place, rejected) <- listed (title 24) afterRename >>= submitExpecting 422 owner "Save" [("title", "")]
            (place, titleOf rejected) @?= (Just (title 24), map ("Not saved: " <>) (titleOf both))
            shared <- shareArticle owner (title 24) afterRename >>= send owner "Create link" [] >>= follow owner "Back to your page"
            titleOf shared @?= titleOf both

            cleared <- follow owner "Clear the search" shared
            (titleOf cleared, fields cleared) @?= (["All articles, page 1 of 3 - Eselsohr"], [""])
            added <- submit owner "Add" [("url", "https://example.com/new"), ("title", "New")] shared
            (titleOf added, take 1 (links added)) @?= (titleOf cleared, [("https://example.com/new", "New")])
        , testCase "a holder who deletes the last article of the last page continues on the page before it" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 101])
            start <- ownPage owner >>= follow owner "All (101)" >>= fmap last . pagesToward owner "Older"
            map snd (links start) @?= ["Article 1"]

            (deleted, page) <- submitAt owner "Delete" [] start
            (deleted, shownPage page) @?= (Just "Article 2", ["Page 2 of 2"])
        , testCase "a title that is rejected because the article was read elsewhere is submitted again from the list of all articles" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 120])
            outdated <- ownPage owner >>= follow owner "Older" >>= listed "Article 21"
            _ <- submit owner "Mark as read" [] outdated

            (place, rejected) <- submitExpecting 409 owner "Save" [("title", "Submitted")] outdated
            (place, shownPage rejected) @?= (Just "Article 21", ["Page 2 of 3"])
            map content (elements ["title"] rejected) @?= ["Not saved: All articles, page 2 of 3 - Eselsohr"]
            (again, accepted) <- listed "Article 21" rejected >>= submitAt owner "Save" []
            (again, shownPage accepted) @?= (Just "Submitted", ["Page 2 of 3"])
            length (links accepted) @?= 50
        , testCase "a title that is rejected because the article lost the tag of the list is submitted again from the list of all articles" . withOwner $ \owner -> do
            store owner [(if even number then tagged "trains" else id) (numberedArticle number) | number <- [1 .. 120]]
            filtered <- ownPage owner >>= send owner "Search" [("tag", "trains")]
            outdated <- listed "Article 30" filtered
            _ <- submit owner "Save" [("tags", "")] outdated

            (place, rejected) <- submitExpecting 409 owner "Save" [("title", "Submitted")] outdated
            (place, map content (elements ["title"] rejected)) @?= (Just "Article 30", ["Not saved: All articles, page 2 of 3 - Eselsohr"])
            [address | element <- allElements rejected, name <- ["href", "action"], Just address <- [attribute name element], "tag=" `Text.isInfixOf` address] @?= []
            (again, accepted) <- listed "Article 30" rejected >>= submitAt owner "Save" [("tags", "")]
            (again, shownPage accepted) @?= (Just "Submitted", ["Page 2 of 3"])
        , testCase "a tag that is not among the 200 most used limits the list by its address, and stands in the form only there" . withOwner $ \owner -> do
            let common number = Text.intercalate ", " ["common " <> Text.show (number `mod` 20) <> " " <> Text.show digit | digit <- [0 .. 9 :: Int]]
            store owner [tagged (if number == 41 then "rare" else common number) (numberedArticle number) | number <- [1 .. 41]]
            let offered page = (length (elements ["option"] page), [content option | option <- elements ["option"] page, content option == "rare" || isJust (attribute "selected" option)])
            page <- ownPage owner
            offered page @?= (201, [])
            rare <- open owner ("/b/" <> bearerOf owner <> "?tag=rare")
            (offered rare, map snd (links rare)) @?= ((202, ["rare"]), ["Article 41"])
        , testCase "a read state that is rejected names its article at the top, where a browser stays because the fragment has no target" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 120])
            outdated <- ownPage owner >>= follow owner "Older" >>= listed "Article 22"
            _ <- submit owner "Mark as read" [] outdated

            (place, rejected) <- submitExpecting 409 owner "Mark as read" [] outdated
            (place, shownPage rejected) @?= (Nothing, ["Page 2 of 3"])
            address <- case addresses [message | message <- elements ["div"] rejected, attribute "class" message == Just "error"] of
                [(address, "Article 22")] -> pure address
                found -> assertFailure ("the message has the links " <> show found)
            opened <- open owner address
            map content (elements ["title"] opened) @?= ["All articles, page 2 of 3 - Eselsohr"]
            targetOf address opened @?= Just "Article 22"
        , testCase "a read state of a deleted article leads to the notice at the top" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 3])
            outdated <- ownPage owner >>= listed "Article 2"
            _ <- submit owner "Delete" [] outdated

            (place, rejected) <- submitExpecting 409 owner "Mark as read" [] outdated
            (place, map snd (links rejected)) @?= (Nothing, ["Article 3", "Article 1"])
            [content message | message <- elements ["p"] rejected, attribute "class" message == Just "error"] @?= ["The article you edited no longer exists."]
        , testCase "the owner shares the collection with the values that the form suggests, until exactly the end of the seventh day" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 2])
            let today = owner `at` day 0
            shared <- ownPage today >>= send today "Share this collection" [] >>= send today "Create link" [] >>= newLink
            page <- open (owner `at` day 6) shared
            (map snd (links page), map formButton (forms page), expiration page) @?= (["Article 2", "Article 1"], ["Search"], ["This link expires within 24 hours, on 2026-01-08 at 00:00 UTC."])
            assertInvalid (owner `at` day 7) shared
        , testCase "the owner creates a link for a device, which does everything with articles for 90 days, but creates no links" . withOwner $ \owner -> do
            store owner [numberedArticle 1]
            let today = owner `at` day 0
            sharing <- ownPage owner >>= send owner "Share this collection" []
            device <- send today "Create link for a device" [] sharing >>= newLink
            page <- open (owner `at` day 89) device
            map formButton (forms page) @?= ["Add", "Search", "Mark as read", "Save", "Delete"]
            assertInvalid (owner `at` day 90) device

            sharer <- send today "Create link for a device" [("permission", "delegate inspect revoke")] sharing >>= newLink >>= open today
            map formButton (forms sharer) @?= ["Add", "Share this collection", "Search", "Mark as read", "Share", "Save", "Delete"]
        , testCase "a holder chooses permissions, a lifetime, and a name" . withOwner $ \owner -> do
            store owner [numberedArticle 1]
            let today = owner `at` day 0
            sharing <- ownPage owner >>= send owner "Share this collection" []
            shared <- send today "Create link" [("permission", "add"), ("permission", "title"), ("days", "30"), ("name", "Book club")] sharing >>= newLink
            page <- open (owner `at` day 29) shared
            map formButton (forms page) @?= ["Add", "Search", "Save"]
            assertInvalid (owner `at` day 30) shared
        , testCase "the owner creates one-time links for a reader, a device, and one article, each of which opens once, and sees this in the list" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 2])
            let today = owner `at` day 0
                tomorrow = owner `at` day 1
            start <- ownPage today
            sharing <- send today "Share this collection" [] start
            let once = [("one-time", "yes")]
                states page = [state | state <- map content (elements ["p"] page), "opened the link" `Text.isInfixOf` state]
                list = follow tomorrow "Created links" start
            single <- shareArticle today "Article 1" start >>= send today "Create link" once
            reader <- send today "Create link" once sharing
            device <- send today "Create link for a device" once sharing
            sent <- mapM newLink [single, reader, device]
            list >>= (@?= replicate 3 "Nobody has opened the link yet.") . states

            opened <- forM sent $ \address -> do
                page <- open tomorrow address
                (links page, map formButton (forms page)) @?= ([], ["Open the link"])
                shown <- submit tomorrow "Open the link" [] page
                assertInvalid tomorrow address
                pure (map snd (links shown), nub (map formButton (forms shown)), expiration shown)
            opened
                @?= [ (["Article 1"], [], ["This link expires within 6 days, on 2026-01-08 at 00:00 UTC."])
                    , (["Article 2", "Article 1"], ["Search"], ["This link expires within 6 days, on 2026-01-08 at 00:00 UTC."])
                    , (["Article 2", "Article 1"], ["Add", "Search", "Mark as read", "Save", "Delete"], ["This link expires within 89 days, on 2026-04-01 at 00:00 UTC."])
                    ]
            list >>= (@?= replicate 3 "Someone opened the link and got a new address") . map (Text.takeWhile (/= ',')) . states
        , testCase "a contributor and a friend add articles through links of which neither shows any" . withOwner $ \owner -> do
            store owner [numberedArticle 1]
            let today = owner `at` day 2
                share chosen page = send today "Share this collection" [] page >>= send today "Create link" (map ("permission",) chosen)
                permitted page = map content (elements ["li"] page)
                shown = ["This link expires within 7 days, on 2026-01-10 at 00:00 UTC.", "Add an article", "URL", "Title", "Add"]
                received = ["Collection - Eselsohr", "Collection", "Your article was added, unless the collection already contained its URL. This link doesn’t show the articles."]

            created <- ownPage today >>= share ["read", "add", "delegate inspect revoke"]
            permitted created @?= ["add articles", "create further links, which can’t do more than this one"]
            contributor <- newLink created >>= open today
            new <- submit today "Add" [("url", "https://example.com/new"), ("title", "New")] contributor
            texts (elements ["title", "main"] new) @?= received <> shown <> ["Share this collection", "Created links"]
            again <- submit today "Add" [("url", "https://example.com/1"), ("title", "Another title")] new
            again @?= new

            forwarded <- share ["add"] again
            permitted forwarded @?= ["add articles"]
            friend <- newLink forwarded >>= open today
            submit today "Add" [("url", "https://example.com/friend"), ("title", "From a friend")] friend >>= (@?= received <> shown) . texts . elements ["title", "main"]
            everything <- ownPage today
            sort (links everything) @?= [("https://example.com/1", "Article 1"), ("https://example.com/friend", "From a friend"), ("https://example.com/new", "New")]
        , testCase "a phone opens the address of a contributor with a page from another application, and the contributor adds it" . withOwner $ \owner -> do
            store owner [numberedArticle 1]
            contributor <- addLink owner (permitting [AddArticles])
            proposed <- unchanged owner (open contributor ("/b/" <> bearerOf contributor <> "?url=https%3A%2F%2Fexample.com%2F%3Fa%3D1%26b%3D2&title=New%20page"))
            added <- submit contributor "Add" [] proposed
            map (map fieldValue . formFields) (forms added) @?= [["", ""]]
            everything <- ownPage owner
            sort (links everything) @?= [("https://example.com/1", "Article 1"), ("https://example.com/?a=1&b=2", "New page")]
        , testCase "the owner lets someone add one article, and sees in the list that the link is used up" . withOwner $ \owner -> do
            start <- ownPage owner
            sent <- send owner "Share this collection" [] start >>= send owner "Create link" [("permission", "read"), ("permission", "add"), ("additions", "1")] >>= newLink
            let permitted = map content . elements ["li"] <$> follow owner "Created links" start
            permitted >>= (@?= ["add at most 1 more article"]) . drop 1

            page <- open owner sent
            assertBool "the page doesn’t say what is left" ("This link can add at most 1 more article." `elem` map content (elements ["p"] page))
            usedUp <- submit owner "Add" [("url", "https://example.com/1"), ("title", "The only one")] page
            (map formButton (forms usedUp), last (map content (elements ["p"] usedUp))) @?= ([], "This link can’t add any more articles.")
            permitted >>= (@?= ["add no more articles"]) . drop 1
            ownPage owner >>= (@?= [("https://example.com/1", "The only one")]) . links
        , testCase "two friends get a feed each, of which the owner revokes one" . withOwner $ \owner -> do
            store owner [numberedArticle 1]
            let today = owner `at` day 0
                statusAt number address = exchangeStatus <$> respond (owner `at` day number) (requestFor address defaultRequest)
            start <- ownPage today
            forms' <- follow today "Create a feed link" start
            [contents' | (address, "Create a feed link") <- navigation start, let { contents' = [content heading | heading <- elements ["h2"] forms', Just place <- [attribute "id" heading], ("#" <> place) `Text.isSuffixOf` address] }] @?= [["In a feed reader"]]
            feeds <- forM ["Anna", "Ben"] $ \friend -> do
                created <- send today "Create feed link" [("name", friend)] forms'
                map content (elements ["li"] created) @?= ["read all articles with their tags, also those added later"]
                newFeed created
            mapM (statusAt 89) feeds >>= (@?= [200, 200])

            _ <- follow today "Created links" start >>= listed "Anna" >>= submitAt today "Revoke" []
            mapM (statusAt 89) feeds >>= (@?= [404, 200])
            mapM (statusAt 90) feeds >>= (@?= [404, 404])
        , testCase "a feed that the owner creates from the list of a tag only contains its articles, but its link reads the others too" . withOwner $ \owner -> do
            store owner [tagged "cities" (numberedArticle 1), numberedArticle 2]
            let limitsOn page = [content note | note <- elements ["p"] page, "match your search" `Text.isInfixOf` content note]
            forms' <- open owner ("/b/" <> bearerOf owner <> "?tag=cities") >>= follow owner "Create a feed link"
            limitsOn forms' @?= ["The feed only contains the articles that match your search, but the link allows reading all others too."]
            created <- send owner "Create feed link" [] forms'
            shared <- newLink created
            feed <- newFeed created
            (feed, limitsOn created) @?= (shared <> "/feed?tag=cities", ["For a feed reader, with only the articles that match your search: https://eselsohr.example" <> feed])
            entries <- parseFeed . exchangeBody <$> respond owner (requestFor feed defaultRequest)
            map content (elements ["title"] (elements ["entry"] entries)) @?= ["Article 1"]
            open owner shared >>= (@?= ["Article 2", "Article 1"]) . map snd . links
        , testCase "a link that would outlive the one of its holder ends with it" . withOwner $ \owner -> do
            holder <- addLink owner (permitting [ReadArticles, Delegate]){until = day 5}
            let today = holder `at` day 0
            sharing <- ownPage today >>= send today "Share this collection" []
            [content note | field <- elements ["input"] sharing, attribute "name" field == Just "days", note <- described sharing field]
                @?= replicate 2 "Your own link expires within 5 days, on 2026-01-06 at 00:00 UTC, and the new one no later."
            shared <- send today "Create link" [] sharing >>= newLink
            page <- open (holder `at` day 4) shared
            expiration page @?= ["This link expires within 24 hours, on 2026-01-06 at 00:00 UTC."]
            assertInvalid (holder `at` day 5) shared
        , testCase "the owner shares one article from the second page of the list and returns to its place" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 120])
            start <- ownPage owner >>= follow owner "All (120)" >>= follow owner "Older"
            sharing <- shareArticle owner "Article 50" start
            (map content (elements ["h1", "strong"] sharing), map formButton (forms sharing)) @?= (["Share this article", "Article 50"], ["Create link"])
            created <- send owner "Create link" [] sharing
            shared <- newLink created >>= open owner
            map snd (links shared) @?= ["Article 50"]

            forM_ [sharing, created] $ \page -> do
                address <- case navigation page of
                    [(address, "Back to your page")] -> pure address
                    found -> assertFailure ("the page has the links " <> show found)
                back <- open owner address
                (targetOf address back, shownPage back) @?= (Just "Article 50", ["Page 2 of 3"])
        , testCase "a holder shares the article to which its link is limited, whose holder shares it again" . withOwner $ \owner -> do
            store owner [target, other]
            holder <- addLink owner (permitting [ReadArticles, Delegate]){onlyFor = Just target}
            let shareAgain page = send holder "Share this article" [] page >>= send holder "Create link" [("permission", "delegate")] >>= newLink >>= open holder
            page <- ownPage holder >>= shareAgain >>= shareAgain
            (map snd (links page), map formButton (forms page)) @?= (["Target"], ["Share this article"])
        , testCase "the owner revokes a link in the list, which ends the one created with it too" . withOwner $ \owner -> do
            let create title chosen page = send owner "Share this collection" [] page >>= send owner "Create link" (("name", title) : map ("permission",) chosen) >>= newLink
                names page = map content (elements ["h2"] page)
            start <- ownPage owner
            club <- create "Book club" ["add", "delegate inspect revoke"] start
            guest <- open owner club >>= create "Guest" ["add"]
            neighbor <- create "Neighbor" ["add"] start

            list <- follow owner "Created links" start
            names list @?= ["Neighbor", "Book club", "Guest"]
            (place, remaining) <- listed "Book club" list >>= submitAt owner "Revoke" []
            (place, names remaining) @?= (Just "The link “Book club” was revoked and no longer works.", ["Neighbor"])
            mapM_ (assertInvalid owner) [club, guest]
            page <- open owner neighbor
            map formButton (forms page) @?= ["Add"]

            (end, empty) <- listed "Neighbor" remaining >>= submitAt owner "Revoke" []
            (end, names empty) @?= (Just "The link “Neighbor” was revoked and no longer works.", [])
            map snd (navigation empty) @?= ["Back to your page"]
        , testCase "somebody moves in from a browser, adds what was left out by hand, and moves out again" . withOwner $ \owner -> do
            let bookmarks = "<!DOCTYPE NETSCAPE-Bookmark-file-1>\n<DT><A HREF=\"https://example.com/one\">One</A>\n<DT><A HREF=\"https://reader@example.com/two\">Two</A>\n<DT><A HREF=\"https://example.com/three\">Three</A>\n"
            report <- ownPage owner >>= follow owner "Import bookmarks" >>= send owner "Import" [("file", bookmarks)]
            contents ["li"] report @?= ["Two, https://reader@example.com/two (line 3)"]
            page <- follow owner "Back to your page" report >>= submit owner "Add" [("url", "https://example.com/two"), ("title", "Two")]
            map snd (links page) @?= ["Two", "One", "Three"]

            exported <- follow owner "Delete this collection" page >>= download owner "Export bookmarks"
            download owner "Export bookmarks" page >>= (@?= exported)
            neighbor <- anotherOwner owner
            imported <- ownPage neighbor >>= follow neighbor "Import bookmarks" >>= send neighbor "Import" [("file", exported)] >>= follow neighbor "Back to your page"
            map snd (links imported) @?= ["Two", "One", "Three"]
        ]
  where
    target = article 1 "Target"
    other = article 2 "Other"
    shareArticle owner title page = listed title page >>= send owner "Share" [] . ([form | form <- elements ["form"] page, attribute "id" form == Just "share"] <>)
    expiration page = [content note | note <- elements ["p"] page, attribute "class" note == Just "quiet", "This link expires" `Text.isPrefixOf` content note]
    assertInvalid owner address = do
        response <- respond owner (requestFor address defaultRequest)
        exchangeStatus response @?= 404

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

ownPage :: Holder -> IO [Node]
ownPage holder = open holder ("/b/" <> bearerOf holder)

-- | Open any address on the server of the holder.
open :: Holder -> Text -> IO [Node]
open holder path = parsePage . encodeUtf8 <$> receive holder path

receive :: Holder -> Text -> IO Text
receive holder path = do
    response <- respond holder (requestFor path defaultRequest)
    exchangeStatus response @?= 200
    pure (decodeUtf8 (exchangeBody response))

-- | Open the only link of the page that has this text.
follow :: Holder -> Text -> [Node] -> IO [Node]
follow holder text page = named text page >>= open holder

-- | The file behind the only link of the page that has this text.
download :: Holder -> Text -> [Node] -> IO Text
download holder text page = named text page >>= receive holder

named :: Text -> [Node] -> IO Text
named text page = case [address | (address, shown) <- addresses page, shown == text] of
    [address] -> pure address
    found -> assertFailure ("found " <> show (length found) <> " links to " <> show text)

-- | This page and all that follow when a holder opens the link with this text until a page has none, which may take ten steps.
pagesToward :: Holder -> Text -> [Node] -> IO [[Node]]
pagesToward holder text = go (10 :: Int)
  where
    go steps page
        | text `notElem` map snd (navigation page) = pure [page]
        | steps == 0 = assertFailure ("the link " <> show text <> " never ends")
        | otherwise = (page :) <$> (follow holder text page >>= go (steps - 1))

-- | The path of the new link on this page, and that of its feed.
newLink, newFeed :: [Node] -> IO Text
newLink = newAddress (not . ("/feed" `Text.isInfixOf`))
newFeed = newAddress ("/feed" `Text.isInfixOf`)

newAddress :: (Text -> Bool) -> [Node] -> IO Text
newAddress wanted page = case [path | (address, shown) <- addresses (elements ["main"] page), address == shown, wanted address, Just path <- [Text.stripPrefix "https://eselsohr.example" address]] of
    [path] -> pure path
    found -> assertFailure ("found " <> show (length found) <> " new links")

-- | Submit a form like 'submit' whose response is a page instead of a redirect.
send :: Holder -> Text -> [(ByteString, Text)] -> [Node] -> IO [Node]
send holder button typed = fmap snd . submitExpecting 200 holder button typed

-- | Fill in the only form of the page or article with this button, submit it, and open the page that the redirect names.
submit :: Holder -> Text -> [(ByteString, Text)] -> [Node] -> IO [Node]
submit holder button typed = fmap snd . submitAt holder button typed

-- | Submit a form like 'submit', and also return the title of the article or the notice at which a browser continues.
submitAt :: Holder -> Text -> [(ByteString, Text)] -> [Node] -> IO (Maybe Text, [Node])
submitAt = submitExpecting 303

-- | The typed values replace those of the text fields and switch the checkboxes with these values, like a click on each of them.
submitExpecting :: Int -> Holder -> Text -> [(ByteString, Text)] -> [Node] -> IO (Maybe Text, [Node])
submitExpecting status holder button typed page = do
    form <- case filter ((== button) . formButton) (forms page) of
        [form] -> pure form
        found -> assertFailure ("found " <> show (length found) <> " forms with the button " <> show button)
    assertBool "the form lacks a field" (all (\choice -> any (fills choice) (formFields form)) typed)

    let fields = [(fieldName field, encodeUtf8 text) | field <- formFields form, Just text <- [submitted field]] <> formSubmitter form
        submitted field = case fieldKind field of
            Box chosen | chosen == any (`fills` field) typed -> Nothing
            _ -> Just (maybe (fieldValue field) snd (find (`fills` field) typed))
    request <- case formMethod form of
        "post" | [(_, file)] <- fields, formUploads form -> (\request -> requestFor (formAction form) request{requestHeaders = [("Content-Type", uploadType)]}) <$> formRequest (uploadOf file)
        "post" -> requestFor (formAction form) <$> formRequest (renderSimpleQuery False fields)
        "get" -> pure (requestFor (formAction form <> decodeUtf8 (renderSimpleQuery True fields)) defaultRequest)
        method -> assertFailure ("a form with the method " <> show method)
    response <- respond holder request
    exchangeStatus response @?= status
    shown <- case lookup "Location" (exchangeHeaders response) of
        Just location -> open holder (decodeUtf8 location)
        Nothing -> pure (parsePage (exchangeBody response))
    pure (targetOf (formAction form) shown, shown)

targetOf :: Text -> [Node] -> Maybe Text
targetOf address page = listToMaybe [maybe (content item) content (listToMaybe (elements ["h2"] [item])) | item <- elements ["li"] page, attribute "id" item == Just place]
  where
    place = Text.drop 1 (Text.dropWhile (/= '#') address)

-- | A browser doesn’t send the fragment of an address.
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
    , formUploads :: Bool
    , formFields :: [Field]
    , formButton :: Text
    , formSubmitter :: [(ByteString, ByteString)]
    -- ^ The name and value of the button, if it has any.
    }

data Field = Field
    { fieldName :: ByteString
    , fieldValue :: Text
    , fieldKind :: Kind
    }

-- | A checkbox with whether it is chosen at first, a list with the values of its options, or another field.
data Kind = Hidden | Typed | Box Bool | Choice [Text]

fills :: (ByteString, Text) -> Field -> Bool
fills (name, text) field =
    name == fieldName field && case fieldKind field of
        Hidden -> False
        Typed -> True
        Box _ -> text == fieldValue field
        Choice values -> text `elem` values

-- | The form of each button, which can stand elsewhere and name its form.
forms :: [Node] -> [Form]
forms page =
    [ Form (value "method" form) (value "action" form) (attribute "enctype" form == Just "multipart/form-data") (mapMaybe field (elements ["input", "select"] [form])) (content button) [(name, encodeUtf8 (value "value" button)) | Just name <- [nameOf button]]
    | (button, around) <- elementsIn ["button"] page
    , form <- case attribute "form" button of
        Just identifier -> [found | found <- elements ["form"] page, attribute "id" found == Just identifier]
        Nothing -> [found | found@(Element "form" _ _) <- around]
    ]
  where
    nameOf = fmap encodeUtf8 . attribute "name"
    field input = do
        name <- nameOf input
        pure $ case (options input, attribute "type" input) of
            (choices@(first' : _), _) -> Field name (maybe (fst first') fst (find snd choices)) (Choice (map fst choices))
            (_, Just "hidden") -> Field name (value "value" input) Hidden
            (_, Just "checkbox") -> Field name (value "value" input) (Box (isJust (attribute "checked" input)))
            _ -> Field name (value "value" input) Typed
    options select = [(fromMaybe (content option) (attribute "value" option), isJust (attribute "selected" option)) | option <- elements ["option"] [select]]

listed :: Text -> [Node] -> IO [Node]
listed title page = case [item | item <- elements ["li"] page, title `elem` map content (elements ["h2"] [item])] of
    [item] -> pure [item]
    found -> assertFailure ("found " <> show (length found) <> " articles with the title " <> show title)

shownPage :: [Node] -> [Text]
shownPage page = map content (elements ["span"] (elements ["nav"] page))

texts :: [Node] -> [Text]
texts = concatMap $ \case
    Element _ _ children -> texts children
    Content text -> [Text.strip text | not (Text.null (Text.strip text))]

links :: [Node] -> [(Text, Text)]
links = addresses . elements ["li"]

navigation :: [Node] -> [(Text, Text)]
navigation page = addresses (elements ["nav"] page <> [part | part <- elements ["div"] page, attribute "class" part == Just "actions"])

addresses :: [Node] -> [(Text, Text)]
addresses nodes = [(value "href" link, content link) | link <- elements ["a"] nodes]

value :: Text -> Node -> Text
value name = fromMaybe "" . attribute name
