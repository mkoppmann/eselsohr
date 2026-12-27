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
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Eselsohr.Article (ArticleState (..), mkTitle, parseTags, rename, retag, setReadState)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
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
            renamed <- submit host "Save" [("title", "Second"), ("tags", "Haskell, reading  list,,haskell")] added
            links renamed @?= [("https://example.com/a?b=1&c=2", "Second")]
            map content (elements ["bdi"] renamed) @?= ["haskell", "reading list"]
            read' <- submit host "Mark as read" [] renamed
            links read' @?= []
            unread <- follow host "All (1)" read' >>= submit host "Mark as unread" []
            map formButton (forms unread) @?= ["Add", "Share this collection", "Search", "Mark as read", "Share", "Save", "Delete"]
            map content (elements ["bdi"] unread) @?= ["haskell", "reading list"]
            untagged <- submit host "Save" [("tags", "")] unread
            (links untagged, elements ["bdi"] untagged) @?= (links renamed, [])

            deleted <- submit host "Delete" [] unread
            links deleted @?= []
            map formButton (forms deleted) @?= ["Add", "Share this collection"]
        , testCase "a holder deletes an article that it can’t see" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Target" "https://example.com/target" (day 0)
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174003" "Other" "https://example.com/other" (day 0)
            holder <- addGrant owner 1 (Set.singleton DeleteArticles) (OneArticle (collectionIdentifier owner) target) later

            notice <- open host ("/b/" <> holder) >>= submit host "Delete" []
            assertBool "no deletion notice" (any (("The article was deleted." `Text.isInfixOf`) . content) notice)
            remaining <- open host ("/b/" <> ownerToken owner)
            links remaining @?= [("https://example.com/other", "Other")]
        , testCase "the owner deletes the collection, and needs a confirmation for it" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 60])
            shared <- open host ("/b/" <> ownerToken owner) >>= send host "Share this collection" [] >>= send host "Create link" [] >>= newLink
            deletion <- open host ("/b/" <> ownerToken owner) >>= follow host "Older" >>= follow host "Delete this collection"

            back <- follow host "Back to your page" deletion
            shownPage back @?= ["Page 1 of 2"]
            (_, unconfirmed) <- submitExpecting 422 host "Delete collection" [] deletion
            _ <- open host shared
            receipt <- submit host "Delete collection" [("confirm", "yes")] unconfirmed
            map content (elements ["h1"] receipt) @?= ["Collection deleted"]
            mapM_ (assertInvalid host) ["/b/" <> ownerToken owner, shared]
        , testCase "a recipient opens a one-time link, marks an article as read at the new address, and finds nothing at the old one" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 2])
            sent <- addGrant owner 1 (Set.fromList [ReadArticles, ChangeReadState, Delegate]) (WholeCollection (collectionIdentifier owner)) later
            closeGrant owner sent

            opened <- open host ("/b/" <> sent) >>= submit host "Open the link" []
            [content notice | notice <- elements ["p"] opened, attribute "class" notice == Just "notice"] @?= ["Keep the address of this page, for example as a bookmark. It works for everyone who has it, but the one-time link no longer does."]
            read' <- listed "Article 2" opened >>= submit host "Mark as read" []
            (map snd (links read'), filter ((== Just "notice") . attribute "class") (elements ["p"] read')) @?= (["Article 1"], [])
            shared <- send host "Share this collection" [] read' >>= send host "Create link" [] >>= newLink
            _ <- open host shared
            assertInvalid host ("/b/" <> sent)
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
            (renamed, afterTitle) <- listed "Article 48" afterSecond >>= submitAt host "Save" [("title", "Renamed")]
            (renamed, shownPage afterTitle) @?= (Just "Renamed", ["Page 2 of 3"])
            (deleted, afterDeletion) <- listed "Renamed" afterTitle >>= submitAt host "Delete" []
            (deleted, shownPage afterDeletion) @?= (Just "Article 47", ["Page 2 of 3"])
            map snd (links afterDeletion) @?= ["Article " <> Text.show number | number <- [70, 69 .. 51] <> [47, 46 .. 18 :: Int]]

            (added, afterAddition) <- submitAt host "Add" [("url", "https://example.com/new"), ("title", "New")] afterDeletion
            (added, shownPage afterAddition, take 1 (links afterAddition)) @?= (Nothing, ["Page 1 of 3"], [("https://example.com/new", "New")])
        , testCase "the owner works through the articles with a tag, and leaves them with an addition" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner [(if even number then retag (valid (parseTags "c++ & co#1, science")) else id) (numberedArticle number) | number <- [1 .. 120]]
            let titleOf = map content . elements ["title"]
            filtered <- open host ("/b/" <> ownerToken owner) >>= follow host "Older" >>= send host "Search" [("tag", "c++ & co#1")]
            titleOf filtered @?= ["Unread articles, page 1 of 2, tag c++ & co#1 - Eselsohr"]
            start <- follow host "Older" filtered
            (titleOf start, map snd (links start)) @?= (["Unread articles, page 2 of 2, tag c++ & co#1 - Eselsohr"], ["Article " <> Text.show number | number <- [20, 18 .. 2 :: Int]])

            (read', afterRead) <- listed "Article 16" start >>= submitAt host "Mark as read" []
            (read', titleOf afterRead) @?= (Just "Article 14", titleOf start)
            (removed, afterRemoval) <- listed "Article 14" afterRead >>= submitAt host "Save" [("tags", "science")]
            (removed, titleOf afterRemoval, map snd (links afterRemoval)) @?= (Nothing, titleOf start, ["Article " <> Text.show number | number <- [20, 18] <> [12, 10 .. 2 :: Int]])
            (place, rejected) <- listed "Article 12" afterRemoval >>= submitExpecting 422 host "Save" [("title", "")]
            (place, titleOf rejected) @?= (Just "Article 12", ["Not saved: Unread articles, page 2 of 2, tag c++ & co#1 - Eselsohr"])
            shared <- shareArticle host "Article 12" afterRemoval >>= send host "Create link" [] >>= follow host "Back to your page"
            titleOf shared @?= titleOf start

            everything <- follow host "All (59)" shared
            titleOf everything @?= ["All articles, page 1 of 2, tag c++ & co#1 - Eselsohr"]
            (_, invalid) <- submitExpecting 422 host "Add" [("url", "invalid"), ("title", "New")] everything
            titleOf invalid @?= ["Not saved: All articles, page 1 of 2, tag c++ & co#1 - Eselsohr"]
            unfiltered <- follow host "Older" everything >>= follow host "Clear the search"
            titleOf unfiltered @?= ["All articles, page 1 of 3 - Eselsohr"]
            added <- submit host "Add" [("url", "https://example.com/new"), ("title", "New")] everything
            (titleOf added, take 1 (links added)) @?= (["All articles, page 1 of 3 - Eselsohr"], [("https://example.com/new", "New")])
        , testCase "a reader searches within a tag, works through what it finds, and clears the search" . withCollections $ \_ host -> do
            owner <- newCollection host
            let title :: Int -> Text
                title number = (if number > 20 then "Über 100% & <b>#" else "Other ") <> Text.show number
            addArticles owner [rename (valid (mkTitle (title number))) ((if number <= 90 then retag (valid (parseTags "early")) else id) (numberedArticle number)) | number <- [1 .. 120]]
            let titleOf = map content . elements ["title"]
                shown page = map snd (links page)
                fields page = [value "value" field | field <- elements ["input"] page, attribute "type" field == Just "search"] <> [content option | option <- elements ["option"] page, isJust (attribute "selected" option)]
            found <- open host ("/b/" <> ownerToken owner) >>= follow host "All (120)" >>= send host "Search" [("search", " über  100% & <B>#")]
            (titleOf found, fields found, shown found) @?= (["All articles, page 1 of 2, search über 100% & <B># - Eselsohr"], ["über 100% & <B>#"], map title [120, 119 .. 71])
            both <- send host "Search" [("tag", "early")] found >>= follow host "Older"
            (titleOf both, fields both, shown both) @?= (["All articles, page 2 of 2, search über 100% & <B>#, tag early - Eselsohr"], ["über 100% & <B>#", "early"], map title [40, 39 .. 21])

            (read', afterRead) <- listed (title 36) both >>= submitAt host "Mark as read" []
            (read', titleOf afterRead) @?= (Just (title 36), titleOf both)
            (renamed, afterRename) <- listed (title 30) afterRead >>= submitAt host "Save" [("title", "Renamed")]
            (renamed, titleOf afterRename, shown afterRename) @?= (Nothing, titleOf both, map title ([40, 39 .. 31] <> [29, 28 .. 21]))
            (place, rejected) <- listed (title 24) afterRename >>= submitExpecting 422 host "Save" [("title", "")]
            (place, titleOf rejected) @?= (Just (title 24), map ("Not saved: " <>) (titleOf both))
            shared <- shareArticle host (title 24) afterRename >>= send host "Create link" [] >>= follow host "Back to your page"
            titleOf shared @?= titleOf both

            cleared <- follow host "Clear the search" shared
            (titleOf cleared, fields cleared) @?= (["All articles, page 1 of 3 - Eselsohr"], [""])
            added <- submit host "Add" [("url", "https://example.com/new"), ("title", "New")] shared
            (titleOf added, take 1 (links added)) @?= (titleOf cleared, [("https://example.com/new", "New")])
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

            (place, rejected) <- submitExpecting 409 host "Save" [("title", "Submitted")] outdated
            (place, shownPage rejected) @?= (Just "Article 21", ["Page 2 of 3"])
            map content (elements ["title"] rejected) @?= ["Not saved: All articles, page 2 of 3 - Eselsohr"]
            (again, accepted) <- listed "Article 21" rejected >>= submitAt host "Save" []
            (again, shownPage accepted) @?= (Just "Submitted", ["Page 2 of 3"])
            length (links accepted) @?= 50
        , testCase "a title that is rejected because the article lost the tag of the list is submitted again from the list of all articles" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner [(if even number then retag (valid (parseTags "trains")) else id) (numberedArticle number) | number <- [1 .. 120]]
            filtered <- open host ("/b/" <> ownerToken owner) >>= send host "Search" [("tag", "trains")]
            outdated <- listed "Article 30" filtered
            _ <- submit host "Save" [("tags", "")] outdated

            (place, rejected) <- submitExpecting 409 host "Save" [("title", "Submitted")] outdated
            (place, map content (elements ["title"] rejected)) @?= (Just "Article 30", ["Not saved: All articles, page 2 of 3 - Eselsohr"])
            [address | element <- allElements rejected, name <- ["href", "action"], Just address <- [attribute name element], "tag=" `Text.isInfixOf` address] @?= []
            (again, accepted) <- listed "Article 30" rejected >>= submitAt host "Save" [("tags", "")]
            (again, shownPage accepted) @?= (Just "Submitted", ["Page 2 of 3"])
        , testCase "a tag that is not among the 200 most used limits the list by its address, and stands in the form only there" . withCollections $ \_ host -> do
            owner <- newCollection host
            let common number = Text.intercalate ", " ["common " <> Text.show (number `mod` 20) <> " " <> Text.show digit | digit <- [0 .. 9 :: Int]]
            addArticles owner [retag (valid (parseTags (if number == 41 then "rare" else common number))) (numberedArticle number) | number <- [1 .. 41]]
            let offered page = (length (elements ["option"] page), [content option | option <- elements ["option"] page, content option == "rare" || isJust (attribute "selected" option)])
            page <- open host ("/b/" <> ownerToken owner)
            offered page @?= (201, [])
            rare <- open host ("/b/" <> ownerToken owner <> "?tag=rare")
            (offered rare, map snd (links rare)) @?= ((202, ["rare"]), ["Article 41"])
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
        , testCase "the owner shares the collection with the values that the form suggests, until exactly the end of the seventh day" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 2])
            sharing <- open (at 0 host) ("/b/" <> ownerToken owner) >>= send host "Share this collection" []
            shared <- send (at 0 host) "Create link" [] sharing >>= newLink
            page <- open (at 6 host) shared
            (map snd (links page), map formButton (forms page), expiration page) @?= (["Article 2", "Article 1"], ["Search"], ["This link expires within 24 hours, on 2026-01-08 at 00:00 UTC."])
            assertInvalid (at 7 host) shared
        , testCase "the owner creates a link for a device, which does everything with articles for 90 days, but creates no links" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner [numberedArticle 1]
            sharing <- open host ("/b/" <> ownerToken owner) >>= send host "Share this collection" []
            device <- send (at 0 host) "Create link for a device" [] sharing >>= newLink
            page <- open (at 89 host) device
            map formButton (forms page) @?= ["Add", "Search", "Mark as read", "Save", "Delete"]
            assertInvalid (at 90 host) device

            sharer <- send (at 0 host) "Create link for a device" [("permission", "delegate inspect revoke")] sharing >>= newLink >>= open (at 0 host)
            map formButton (forms sharer) @?= ["Add", "Share this collection", "Search", "Mark as read", "Share", "Save", "Delete"]
        , testCase "a holder chooses permissions, a lifetime, and a name" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner [numberedArticle 1]
            sharing <- open host ("/b/" <> ownerToken owner) >>= send host "Share this collection" []
            shared <- send (at 0 host) "Create link" [("permission", "add"), ("permission", "title"), ("days", "30"), ("name", "Book club")] sharing >>= newLink
            page <- open (at 29 host) shared
            map formButton (forms page) @?= ["Add", "Search", "Save"]
            assertInvalid (at 30 host) shared
        , testCase "the owner creates one-time links for a reader, a device, and one article, each of which opens once, and sees this in the list" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 2])
            start <- open (at 0 host) ("/b/" <> ownerToken owner)
            sharing <- send (at 0 host) "Share this collection" [] start
            let once = [("one-time", "yes")]
                states page = [state | state <- map content (elements ["p"] page), "opened the link" `Text.isInfixOf` state]
                list = follow (at 1 host) "Created links" start
            article <- shareArticle (at 0 host) "Article 1" start >>= send (at 0 host) "Create link" once
            reader <- send (at 0 host) "Create link" once sharing
            device <- send (at 0 host) "Create link for a device" once sharing
            sent <- mapM newLink [article, reader, device]
            list >>= (@?= replicate 3 "Nobody has opened the link yet.") . states

            opened <- forM sent $ \address -> do
                page <- open (at 1 host) address
                (links page, map formButton (forms page)) @?= ([], ["Open the link"])
                shown <- submit (at 1 host) "Open the link" [] page
                assertInvalid (at 1 host) address
                pure (map snd (links shown), nub (map formButton (forms shown)), expiration shown)
            opened
                @?= [ (["Article 1"], [], ["This link expires within 6 days, on 2026-01-08 at 00:00 UTC."])
                    , (["Article 2", "Article 1"], ["Search"], ["This link expires within 6 days, on 2026-01-08 at 00:00 UTC."])
                    , (["Article 2", "Article 1"], ["Add", "Search", "Mark as read", "Save", "Delete"], ["This link expires within 89 days, on 2026-04-01 at 00:00 UTC."])
                    ]
            list >>= (@?= replicate 3 "Someone opened the link and got a new address") . map (Text.takeWhile (/= ',')) . states
        , testCase "a contributor and a friend add articles through links of which neither shows any" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner [numberedArticle 1]
            let today = at 2 host
                share chosen page = send today "Share this collection" [] page >>= send today "Create link" (map ("permission",) chosen)
                permitted page = map content (elements ["li"] page)
                shown = ["This link expires within 7 days, on 2026-01-10 at 00:00 UTC.", "Add an article", "URL", "Title", "Add"]
                received = ["Collection - Eselsohr", "Collection", "Your article was added, unless the collection already contained its URL. This link doesn’t show the articles."]

            created <- open today ("/b/" <> ownerToken owner) >>= share ["read", "add", "delegate inspect revoke"]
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
            everything <- open today ("/b/" <> ownerToken owner)
            sort (links everything) @?= [("https://example.com/1", "Article 1"), ("https://example.com/friend", "From a friend"), ("https://example.com/new", "New")]
        , testCase "the owner lets someone add one article, and sees in the list that the link is used up" . withCollections $ \_ host -> do
            owner <- newCollection host
            start <- open host ("/b/" <> ownerToken owner)
            sent <- send host "Share this collection" [] start >>= send host "Create link" [("permission", "read"), ("permission", "add"), ("additions", "1")] >>= newLink
            let permitted = map content . elements ["li"] <$> follow host "Created links" start
            permitted >>= (@?= ["add at most 1 more article"]) . drop 1

            page <- open host sent
            assertBool "the page doesn’t say what is left" ("This link can add at most 1 more article." `elem` map content (elements ["p"] page))
            usedUp <- submit host "Add" [("url", "https://example.com/1"), ("title", "The only one")] page
            (map formButton (forms usedUp), last (map content (elements ["p"] usedUp))) @?= ([], "This link can’t add any more articles.")
            permitted >>= (@?= ["add no more articles"]) . drop 1
            open host ("/b/" <> ownerToken owner) >>= (@?= [("https://example.com/1", "The only one")]) . links
        , testCase "a link that would outlive the one of its holder ends with it" . withCollections $ \_ host -> do
            owner <- newCollection host
            holder <- addGrant owner 1 (Set.fromList [ReadArticles, Delegate]) (WholeCollection (collectionIdentifier owner)) (day 5)
            sharing <- open (at 0 host) ("/b/" <> holder) >>= send (at 0 host) "Share this collection" []
            [content note | field <- elements ["input"] sharing, attribute "name" field == Just "days", note <- described sharing field]
                @?= ["Your own link expires within 5 days, on 2026-01-06 at 00:00 UTC, and the new one no later."]
            shared <- send (at 0 host) "Create link" [] sharing >>= newLink
            page <- open (at 4 host) shared
            expiration page @?= ["This link expires within 24 hours, on 2026-01-06 at 00:00 UTC."]
            assertInvalid (at 5 host) shared
        , testCase "the owner shares one article from the second page of the list and returns to its place" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 120])
            start <- open host ("/b/" <> ownerToken owner) >>= follow host "All (120)" >>= follow host "Older"
            sharing <- shareArticle host "Article 50" start
            (map content (elements ["h1", "strong"] sharing), map formButton (forms sharing)) @?= (["Share this article", "Article 50"], ["Create link"])
            created <- send host "Create link" [] sharing
            shared <- newLink created >>= open host
            map snd (links shared) @?= ["Article 50"]

            forM_ [sharing, created] $ \page -> do
                address <- case navigation page of
                    [(address, "Back to your page")] -> pure address
                    found -> assertFailure ("the page has the links " <> show found)
                back <- open host address
                (targetOf address back, shownPage back) @?= (Just "Article 50", ["Page 2 of 3"])
        , testCase "a holder shares the article to which its link is limited, whose holder shares it again" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Target" "https://example.com/target" (day 0)
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174003" "Other" "https://example.com/other" (day 0)
            holder <- addGrant owner 1 (Set.fromList [ReadArticles, Delegate]) (OneArticle (collectionIdentifier owner) target) later
            let shareAgain address = open host address >>= send host "Share this article" [] >>= send host "Create link" [("permission", "delegate")] >>= newLink
            page <- shareAgain ("/b/" <> holder) >>= shareAgain >>= open host
            (map snd (links page), map formButton (forms page)) @?= (["Target"], ["Share this article"])
        , testCase "the owner revokes a link in the list, which ends the one created with it too" . withCollections $ \_ host -> do
            owner <- newCollection host
            let start = "/b/" <> ownerToken owner
                create name permissions address = open host address >>= send host "Share this collection" [] >>= send host "Create link" (("name", name) : [("permission", permission) | permission <- permissions]) >>= newLink
                names page = map content (elements ["h2"] page)
            club <- create "Book club" ["add", "delegate inspect revoke"] start
            guest <- create "Guest" ["add"] club
            neighbor <- create "Neighbor" ["add"] start

            list <- open host start >>= follow host "Created links"
            names list @?= ["Neighbor", "Book club", "Guest"]
            (place, remaining) <- listed "Book club" list >>= submitAt host "Revoke" []
            (place, names remaining) @?= (Just "Neighbor", ["Neighbor"])
            mapM_ (assertInvalid host) [club, guest]
            page <- open host neighbor
            map formButton (forms page) @?= ["Add"]

            (nowhere, empty) <- listed "Neighbor" remaining >>= submitAt host "Revoke" []
            (nowhere, names empty) @?= (Nothing, [])
            map snd (navigation empty) @?= ["Back to your page"]
        ]
  where
    at time host = host{hostClock = pure (day time)}
    shareArticle host title page = listed title page >>= send host "Share" [] . ([form | form <- elements ["form"] page, attribute "id" form == Just "share"] <>)
    expiration page = [content note | note <- elements ["p"] page, attribute "class" note == Just "quiet", "This link expires" `Text.isPrefixOf` content note]
    assertInvalid host address = do
        response <- answerOf host (requestFor address defaultRequest)
        exchangeStatus response @?= 404

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

open :: CollectionHost -> Text -> IO [Node]
open host path = do
    page <- answerOf host (requestFor path defaultRequest)
    exchangeStatus page @?= 200
    pure (parsePage (exchangeBody page))

-- | Open the link to another list or page that has this text, also in a notice about the current one.
follow :: CollectionHost -> Text -> [Node] -> IO [Node]
follow host text page = case [address | (address, shown) <- navigation page <> addresses [notice | notice <- elements ["div"] page, attribute "class" notice == Just "notice"], shown == text] of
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

newLink :: [Node] -> IO Text
newLink page = case [path | (address, shown) <- addresses (elements ["main"] page), address == shown, Just path <- [Text.stripPrefix "https://eselsohr.example" address]] of
    [path] -> pure path
    found -> assertFailure ("found " <> show (length found) <> " new links")

-- | Submit a form like 'submit' whose response is a page instead of a redirect.
send :: CollectionHost -> Text -> [(ByteString, Text)] -> [Node] -> IO [Node]
send host button typed = fmap snd . submitExpecting 200 host button typed

-- | Fill in the only form of the page or article with this button, submit it, and open the page that the redirect names.
submit :: CollectionHost -> Text -> [(ByteString, Text)] -> [Node] -> IO [Node]
submit host button typed = fmap snd . submitAt host button typed

-- | Submit a form like 'submit', and also return the title of the article at which a browser continues.
submitAt :: CollectionHost -> Text -> [(ByteString, Text)] -> [Node] -> IO (Maybe Text, [Node])
submitAt = submitExpecting 303

-- | The typed values replace those of the text fields and switch the checkboxes with these values, like a click on each of them.
submitExpecting :: Int -> CollectionHost -> Text -> [(ByteString, Text)] -> [Node] -> IO (Maybe Text, [Node])
submitExpecting status host button typed page = do
    form <- case filter ((== button) . formButton) (forms page) of
        [form] -> pure form
        found -> assertFailure ("found " <> show (length found) <> " forms with the button " <> show button)
    assertBool "the form lacks a field" (all (\choice -> any (fills choice) (formFields form)) typed)

    let fields = [(fieldName field, encodeUtf8 text) | field <- formFields form, Just text <- [submitted field]] <> formSubmitter form
        submitted field = case fieldKind field of
            Box chosen | chosen == any (`fills` field) typed -> Nothing
            _ -> Just (maybe (fieldValue field) snd (find (`fills` field) typed))
    request <- case formMethod form of
        "post" -> requestFor (formAction form) <$> formRequest "" "" (renderSimpleQuery False fields)
        "get" -> pure (requestFor (formAction form <> decodeUtf8 (renderSimpleQuery True fields)) defaultRequest)
        method -> assertFailure ("a form with the method " <> show method)
    response <- answerOf host request
    exchangeStatus response @?= status
    shown <- case lookup "Location" (exchangeHeaders response) of
        Just location -> open host (decodeUtf8 location)
        Nothing -> pure (parsePage (exchangeBody response))
    pure (targetOf (formAction form) shown, shown)

targetOf :: Text -> [Node] -> Maybe Text
targetOf address page = listToMaybe [Text.concat (map content (elements ["h2"] [item])) | item <- elements ["li"] page, attribute "id" item == Just place]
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
    [ Form (value "method" form) (value "action" form) (mapMaybe field (elements ["input", "select"] [form])) (content button) [(name, encodeUtf8 (value "value" button)) | Just name <- [nameOf button]]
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
