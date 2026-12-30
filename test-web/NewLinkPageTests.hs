{- |
Module      : NewLinkPageTests
Description : Tests of requests for links through the whole application

The tests open the new links that the responses show.
A request beyond the presenting link, or below one that can do nothing, must receive the same response as an unknown bearer and store no grant, also while another connection writes.
A request without exactly one valid scope and lifetime must be rejected, instead of being completed with a default.
-}
module NewLinkPageTests (newLinkPageTests) where

import Control.Monad (foldM, forM, forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List (partition, sort, subsequences)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (addUTCTime)
import Eselsohr.Article (Article)
import Eselsohr.Capability (Permission (..))
import Eselsohr.SQLite (Only (..))
import Eselsohr.SQLite qualified as SQL
import Faults
import Holders
import Markup
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import WebFixtures
import Prelude hiding (until)

newLinkPageTests :: TestTree
newLinkPageTests = testGroup "Requests for links" [newLinkTests, deniedTests, rejectedTests]

newLinkTests :: TestTree
newLinkTests =
    testGroup
        "New links"
        [ testCase "the owner gets a link to one article, which no other page shows" . withOwner $ \owner -> do
            let shared = article 1 "Shared"
            store owner [shared, article 2 "Private"]

            response <- submit (owner `at` day 0) "link" (("name", "For a neighbor") : asking "read" (identifierOf shared))
            assertStatus 200 response
            response `contains` ["The link expires within 7 days, on 2026-01-08 at 00:00 UTC."]
            neighbor <- newLink owner response

            page <- open (neighbor `at` day 6)
            page `contains` [">Shared</a>", "This link expires within 24 hours, on 2026-01-08 at 00:00 UTC."]
            page `lacks` ["Private", "<form", "For a neighbor", bearerOf owner]
            open (neighbor `at` day 7) >>= assertDenied
            openAt owner "?all" >>= (`lacks` [secretOf neighbor])
        , testCase "a link has the requested permissions, or none" . withOwner $ \owner -> do
            forM_ [("", "This link offers no actions on this page."), ("add", "action=\"/b/")] $ \(chosen, expected) -> do
                page <- submit owner "link" (asking chosen "collection") >>= newLink owner >>= open
                page `contains` [expected]
                page `lacks` ["No articles yet."]
            storedPermissions owner >>= (@?= [[], ["add"], ["add", "delegate", "delete", "inspect", "read", "revoke", "state", "tags", "title"]])
        , testCase "a link that would outlive the presented one shows the deadline of both" . withOwner $ \owner -> do
            holder <- addLink owner (permitting [ReadArticles, Delegate]){until = addUTCTime 3600 (day 3)}
            submit (holder `at` day 0) "link" (asking "read" "collection") >>= (`contains` ["The link expires within 4 days, on 2026-01-04 at 01:00 UTC."])
        , testCase "the page shows the name of the link as text, of unknown language and direction" . withOwner $ \owner -> do
            let named fields = do
                    page <- pageOf <$> submit owner "link" (fields <> asking "read" "collection")
                    pure [(attribute "lang" name, attribute "dir" name, content name) | (label, name) <- zip <*> drop 1 $ elements ["p"] page, content label == "Its name:"]
            named [("name", " <b>Book</b> &amp; \x2069\x202e club ")] >>= (@?= [(Just "", Just "auto", "<b>Book</b> &amp; \x2069\x202e club")])
            mapM named [[], [("name", " ")]] >>= (@?= [[], []])
        , testCase "the way back and the page of a refused request keep the list and its page" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 120])
            let ask = submit owner "link?all&page=2&goto=https://evil.example"
            refused <- ask (asking "read" (identifierOf (numberedArticle 121)))
            assertStatus 409 refused
            refused `contains` ["All articles, page 2 of 3"]
            page <- pageOf <$> ask (asking "read" "collection")
            [attribute "href" link | nav <- elements ["nav"] page, link <- elements ["a"] [nav]] @?= [Just ("/b/" <> bearerOf owner <> "?all&page=2")]
        , testCase "the page says what the link permits, in the words of the form" . withOwner $ \owner -> do
            store owner [target]
            forM_ (permittedTexts <> uselessTexts) $ \(chosen, scope, items, notes) -> do
                page <- pageOf <$> submit owner "link" (asking chosen scope)
                let heading = if scope == "collection" then "New link to the collection" else "New link to one article"
                contents ["title", "h1"] page @?= [heading <> " - Eselsohr", heading]
                (chosen, scope, contents ["li"] page, notesOn page) @?= (chosen, scope, items, notes)

            -- A link at the last depth can’t issue others.
            third <- foldM (\holder _ -> addLink holder (permitting everything)) owner [1 .. 3 :: Int]
            page <- pageOf <$> submit third "link" (asking "read delegate inspect revoke" "collection")
            (contents ["li"] page, notesOn page) @?= ([readsAll], [canDo])
        , testCase "the page with a new one-time link says so, and that the holder has to leave the only opening to someone else" . withOwner $ \owner -> do
            store owner [target]
            forM_
                [ ("read", "collection", "New one-time link to the collection", "Whoever opens the link can")
                , ("read", identifierOf target, "New one-time link to one article", "Whoever opens the link can")
                , ("title", "collection", "New one-time link to the collection", "Whoever opens the link can do nothing with it.")
                ]
                $ \(permission, scope, heading, whoever) -> do
                    response <- submit owner "link" (("one-time", "yes") : asking permission scope)
                    shared <- newLink owner response
                    let page = pageOf response
                    contents ["h1"] page @?= [heading]
                    take 1 (notesOn page) @?= [whoever]
                    noticeOn page @?= ["Copy this link now. Eselsohr doesn’t store it and can’t show it again. Only the first person who opens it gets access, so don’t try it out here.", urlOf shared]
        , testCase "the page says for what each of the two addresses of a link is that only reads" . withOwner $ \owner -> do
            response <- submit owner "link" (asking "read" "collection")
            shared <- newLink owner response
            noticeOn (pageOf response) @?= ["Copy this link now. Eselsohr doesn’t store it and can’t show it again.", "For a browser: " <> urlOf shared, "For a feed reader: " <> urlOf shared <> "/feed"]
        , testCase "the page says how many articles the link can add if this is limited, and that no further link can" . withOwner $ \owner -> do
            store owner [target]
            forM_ limitedTexts $ \(chosen, scope, number, items, notes) -> do
                page <- pageOf <$> submit owner "link" (("additions", number) : asking chosen scope)
                (chosen, scope, contents ["li"] page, notesOn page) @?= (chosen, scope, items, canDo : notes)
        , testCase "the page promises exactly what the link’s own page offers, with and without a limit of additions" . withOwner $ \owner -> do
            store owner [target]
            forM_ [(chosen, scope, number) | chosen <- subsequences ["read", "add", "title", "tags", "state", "delete", "delegate inspect revoke"], scope <- ["collection", identifierOf target], number <- ["", "3"]] $ \choice@(chosen, scope, number) -> do
                response <- submit owner "link" (("additions", number) : asking (Text.unwords chosen) scope)
                own <- newLink owner response >>= open
                let says text = ByteString.isInfixOf text . exchangeBody
                    -- The page of such a link can’t name an article, but a request with an identifier from another link deletes or shares it.
                    unseen = scope == "collection" && "delete" `elem` chosen
                (choice, says "can do nothing with it" response) @?= (choice, says "This link offers no actions on this page." own && not unseen)
                (choice, says "<li>create further links" response) @?= (choice, says ">Share this " own || unseen && "delegate inspect revoke" `elem` chosen)
                (choice, says "/feed" response) @?= (choice, says "Feed of new articles" own)
                (choice, says "<li>add articles" response, says "<li>add at most 3 more articles" response) @?= (choice, says "/add" own && number == "", says "This link can add at most 3 more articles." own)
        ]

-- | What the page with a new link says for these permissions and this scope.
permittedTexts, uselessTexts :: [(Text, Text, [Text], [Text])]
permittedTexts =
    [ ("read add title tags state delete delegate inspect revoke", "collection", [readsAll, "add articles", "mark articles as read or unread, for everyone", "change titles", "change tags", "delete articles permanently", delegates], [canDo])
    , ("read", "collection", [readsAll], [canDo])
    , ("add", "collection", ["add articles"], [canDo])
    , ("add title state", "collection", ["add articles"], [canDo, "To mark articles as read or change titles, the link also has to allow reading."])
    , ("delete", "collection", ["delete articles permanently"], [canDo, deletesUnseen])
    , ("add delegate", "collection", ["add articles", delegates], [canDo])
    , ("read add title tags state delete delegate inspect revoke", identifierOf target, ["read the article and its tags", "mark the article as read or unread, for everyone", "change the title of the article", "change the tags of the article", "delete the article permanently", "create further links to the article, which can’t do more than this one"], [canDo])
    , ("delete tags title state", identifierOf target, ["delete the article permanently"], [canDo, "To mark the article as read, change its title, or change its tags, the link also has to allow reading."])
    , ("delete state", identifierOf target, ["delete the article permanently"], [canDo, "To mark the article as read, the link also has to allow reading."])
    ]
uselessTexts =
    [ ("inspect revoke", "collection", [], [nothing])
    , ("delegate", "collection", [], [nothing])
    , ("add delegate", identifierOf target, [], [nothing])
    , ("title", "collection", [], [nothing, "To change titles, the link also has to allow reading."])
    , ("state", "collection", [], [nothing, "To mark articles as read, the link also has to allow reading."])
    ]
  where
    nothing = "Whoever has the link can do nothing with it."

-- | The same with a limit of additions.
limitedTexts :: [(Text, Text, Text, [Text], [Text])]
limitedTexts =
    [ ("read add", "collection", "1", [readsAll, "add at most 1 more article"], [])
    , ("add", "collection", "1000", ["add at most 1000 more articles"], [counted])
    , ("add delete delegate", "collection", "2", ["add at most 2 more articles", "delete articles permanently", "create further links, which can’t add articles or do more than this one"], [deletesUnseen, counted])
    , ("add delegate inspect revoke", "collection", "2", ["add at most 2 more articles"], [counted])
    , ("read", "collection", "2", [readsAll], [])
    , ("add delete delegate", identifierOf target, "2", ["delete the article permanently", "create further links to the article, which can’t do more than this one"], [])
    ]
  where
    counted = "Adding an article that the collection already contains counts too."

canDo, readsAll, delegates, deletesUnseen :: Text
canDo = "Whoever has the link can"
readsAll = "read all articles with their tags, also those added later"
delegates = "create further links, which can’t do more than this one"
deletesUnseen = "Without reading, deleting only works for articles that someone knows from another link."

-- | The text of the notice, and each address below it.
noticeOn :: [Node] -> [Text]
noticeOn page = [Text.strip (Text.concat (map content parts)) | Element _ [("class", "notice")] children <- elements ["div"] page, parts <- [text | text@(Content _) <- children] : [[part] | part@(Element "p" _ _) <- children]]

urlOf :: Holder -> Text
urlOf shared = "https://eselsohr.example/b/" <> bearerOf shared

-- | The paragraphs about the permissions of the new link.
notesOn :: [Node] -> [Text]
notesOn page = [content note | (note, around) <- elementsIn ["p"] page, attribute "class" note /= Just "quiet", Just "notice" `notElem` map (attribute "class") around]

deniedTests :: TestTree
deniedTests =
    testGroup
        "Denied requests"
        [ testCase "a request beyond the presented link stores nothing" . withOwner $ \owner -> do
            store owner [target, other]
            withoutDelegate <- addLink owner (permitting (allBut [Delegate]))
            withoutReading <- addLink owner (permitting (allBut [ReadArticles]))
            contributor <- addLink owner (permitting [AddArticles, Delegate])
            limited <- addLink owner (permitting everything){onlyFor = Just target}
            expired <- addLink owner (permitting everything){until = day 0}

            unchanged owner $ do
                forM_
                    [ (withoutDelegate, "read", "collection")
                    , (withoutReading, "read", "collection")
                    , (withoutReading, "read", identifierOf target)
                    , (contributor, "read add", "collection")
                    , (limited, "read", "collection")
                    , (limited, "read", identifierOf other)
                    , (expired, "read", "collection")
                    , (stranger owner, "read", "collection")
                    ]
                    $ \(holder, permission, scope) -> submit holder "link" (asking permission scope) >>= assertDenied
                holdWriteLock owner . forM_ [withoutDelegate, expired, stranger owner] $ \holder ->
                    submit holder "link" (asking "read" "collection") >>= assertDenied
            submit limited "link" (asking "read" (identifierOf target)) >>= assertStatus 200
        , testCase "a link that can do nothing issues none, so it can’t use up the places for links" . withOwner $ \owner -> do
            store owner [target]
            forM_ [("delegate inspect revoke", "collection"), ("title tags state delegate", "collection"), ("add title tags state delegate", identifierOf target)] $ \(useless, scope) -> do
                response <- submit owner "link" (asking useless scope)
                response `contains` ["Whoever has the link can do nothing with it."]
                holder <- newLink owner response
                unchanged owner . forM_ [(chosen, reached) | chosen <- ["", "delegate"], reached <- ["collection", identifierOf target]] $ \(chosen, reached) ->
                    submit holder "link" (asking chosen reached) >>= assertDenied
        , testCase "a link that could only pass on additions issues links exactly if these have no limit" . withOwner $ \owner -> do
            let contributor number = submit owner "link" (("additions", number) : asking "add delegate inspect revoke" "collection") >>= newLink owner
            unlimited <- contributor ""
            submit unlimited "link" (asking "add" "collection") >>= assertStatus 200

            limited <- contributor "3"
            unchanged owner . forM_ ["", "delegate", "add"] $ \chosen ->
                submit limited "link" (asking chosen "collection") >>= assertDenied
        , testCase "a link at the last depth issues nothing" . withOwner $ \owner -> do
            let ask holder = submit holder "link" (asking "read delegate" "collection")
            fourth <- foldM (\holder _ -> ask holder >>= newLink holder) owner [1 .. 4 :: Int]
            unchanged owner (ask fourth >>= assertDenied)
        , testCase "a link that expires during its request is denied" . withOwner $ \owner -> do
            holder <- addLink owner (permitting [ReadArticles, Delegate]){until = day 1}
            clock <- clockWithSamples 1 (day 0) (day 1)
            unchanged owner (submit (holder `withClock` clock) "link" (asking "read" "collection") >>= assertDenied)
        ]

rejectedTests :: TestTree
rejectedTests =
    testGroup
        "Rejected requests"
        [ testCase "a missing, repeated, or malformed field stores nothing" . withOwner $ \owner ->
            unchanged owner . forM_ malformed $ \fields -> do
                response <- submit owner "link" fields
                (fields, exchangeStatus response) @?= (fields, 400)
        , testCase "a link to a missing article is refused on the page of the holder" . withOwner $ \owner -> do
            store owner [article 1 "Remaining"]
            contributor <- addLink owner (permitting [AddArticles, Delegate])
            unchanged owner . forM_ [(owner, contains), (contributor, lacks)] $ \(holder, containsOrLacks) -> do
                response <- submit holder "link" (asking "" (identifierOf other))
                assertStatus 409 response
                response `contains` ["The article for the new link no longer exists, so no link was created."]
                response `containsOrLacks` ["Remaining"]
        , testCase "a holder can’t use the last places, which are left to the owner" . withOwner $ \owner -> do
            holder <- addLink owner (permitting [ReadArticles, Delegate])
            let ask person = submit person "link" (asking "read" "collection")
                refused person = unchanged owner $ do
                    response <- ask person
                    assertStatus 409 response
                    response `contains` ["This collection has no place for another link, so none was created. It accepts links again once enough others have been revoked. Expired links count too."]
            _ <- addLinks owner (replicate 898 (permitting []){until = day 0})
            refused holder
            ask owner >>= assertStatus 200
            _ <- addLinks owner (replicate 99 (permitting []){until = day 0})
            refused owner
        ]
  where
    malformed =
        [ []
        , [("days", "7")]
        , [("scope", "collection")]
        , asking "read" ""
        , asking "read" "Collection"
        , asking "read" (Text.toUpper (identifierOf target))
        , asking "owner" "collection"
        ]
            <> map
                (<> asking "read" "collection")
                [ [("scope", identifierOf target)]
                , [("days", "1")]
                , [("permission", "")]
                , [("name", "a\NUL")]
                , [("name", "a"), ("name", "b")]
                , [("one-time", "")]
                , [("one-time", "yes"), ("one-time", "yes")]
                ]
            <> [map ("additions",) numbers <> asking "add" "collection" | numbers <- [["0"], ["1001"], ["-1"], ["1.5"], [" 3"], ["three"], ["18446744073709551617"], ["3", "3"], ["", "3"]]]
            <> [[("permission", "read"), ("scope", "collection"), ("days", days)] | days <- ["", "0", "-1", "1.5", " 7", "7 ", "7 days", "36501", "18446744073709551617"]]

-- | The fields of the form for a link with these permissions, if any, that ends after seven days.
asking :: Text -> Text -> [(Text, Text)]
asking chosen scope = [("permission", chosen) | chosen /= ""] <> [("scope", scope), ("days", "7")]

target, other :: Article
target = article 1 "Target"
other = article 2 "Other"

-- | The holder of the new link on this page, whose only links are the new one, maybe its feed, and the one back to the page of the presented one.
newLink :: Holder -> Exchange -> IO Holder
newLink presented response = case [(address, content link) | link <- elements ["a"] page, Just address <- [attribute "href" link]] of
    (address, shown) : rest
        | Just bearer <- Text.stripPrefix "https://eselsohr.example/b/" address
        , ([(back, _)], feeds) <- partition ((== "Back to your page") . snd) rest -> do
            let new = presented{bearerOf = bearer}
            (shown, Text.takeWhile (/= '#') back) @?= (address, "/b/" <> bearerOf presented)
            feeds @?= [(address <> "/feed", address <> "/feed") | _ <- feeds]
            externalLinks page @?= [(new', Just "noreferrer") | (new', _) <- (address, shown) : feeds]
            -- Whoever tries the link and returns would otherwise find that this page is gone.
            [attribute "target" link | link <- elements ["a"] page] @?= map (const (Just "_blank")) (address : map fst feeds) <> [Nothing]
            filter (ByteString.isInfixOf (encodeUtf8 (secretOf new)) . snd) (exchangeHeaders response) @?= []
            [Text.take (Text.length bearer) (Text.drop 3 found) | (_, found) <- Text.breakOnAll "/b/" (decodeUtf8 (exchangeBody response))] @?= concat [[bearer, bearer] | _ <- address : map fst feeds] <> [bearerOf presented]
            pure new
    links -> assertFailure ("unexpected links: " <> show links)
  where
    page = pageOf response

-- | The names of the permissions of each link, in an order that doesn’t depend on the identifiers.
storedPermissions :: Holder -> IO [[Text]]
storedPermissions holder = withDatabase holder $ \connection -> do
    links <- SQL.query_ connection "SELECT id FROM capability"
    sort <$> forM links (\link -> map fromOnly <$> SQL.query connection "SELECT permission FROM capability_permission WHERE capability_id = ? ORDER BY permission" (link :: Only ByteString))
