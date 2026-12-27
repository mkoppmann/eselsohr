{- |
Module      : LinkPageTests
Description : Tests of requests for links through the whole application

The tests send requests to the application in process, with real collections, and open the new links that the responses show.
A request beyond the presenting link, or below one that can do nothing, must receive the same response as an unknown bearer and store no grant, also while another connection writes.
A request without exactly one valid scope and lifetime must be rejected, instead of being completed with a default.
-}
module LinkPageTests (linkPageTests) where

import Control.Monad (foldM, forM_, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List (subsequences)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (addUTCTime)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Id (renderArticleId)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Markup
import Network.HTTP.Types (renderSimpleQuery)
import Network.Wai (queryString)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import WebFixtures

linkPageTests :: TestTree
linkPageTests =
    testGroup
        "Requests for links"
        [ testCase "the owner gets a link to one article, which no other page shows" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Shared" "https://example.com/shared" (day 0)
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174003" "Private" "https://example.com/private" (day 0)

            response <- askForLink host{hostClock = pure (day 0)} (ownerToken owner) [("permission", "read"), ("scope", encodeUtf8 (renderArticleId target)), ("days", "7"), ("name", "For a neighbor")]
            (exchangeStatus response, lookup "Location" (exchangeHeaders response)) @?= (200, Nothing)
            assertContains (exchangeBody response) "The link expires within 7 days, on 2026-01-08 at 00:00 UTC."
            link <- newLink (ownerToken owner) response

            page <- exchangeBody <$> answerOf host{hostClock = pure (day 6)} (pageRequest link)
            mapM_ (assertContains page) [">Shared</a>", "This link expires within 24 hours, on 2026-01-08 at 00:00 UTC."]
            mapM_ (assertMissing page) ["Private", "<form", "For a neighbor", encodeUtf8 (ownerToken owner)]
            expired <- answerOf host{hostClock = pure (day 7)} (pageRequest link)
            unknownPage host owner >>= assertSameResponse expired

            afterward <- ownerPage host owner
            assertMissing afterward (encodeUtf8 (secretOf link))
        , testCase "a link has the requested permissions, or none" . withCollections $ \_ host -> do
            owner <- newCollection host
            forM_ [([], "This link offers no actions on this page."), (["add"], "action=\"/b/")] $ \(permissions, expected) -> do
                link <- askForLink host (ownerToken owner) ([("permission", permission) | permission <- permissions] <> [("scope", "collection"), ("days", "1")]) >>= newLink (ownerToken owner)
                page <- exchangeBody <$> answerOf host (pageRequest link)
                assertContains page expected
                assertMissing page "No articles yet."
            storedGrants owner >>= (@?= [[], ["add"], ["add", "delegate", "delete", "inspect", "read", "revoke", "state", "tags", "title"]])
        , testCase "the page with a new link says what it permits, in the words of the form" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Target" "https://example.com/target" (day 0)
            holder <- addGrant owner 1 (Set.fromList [minBound .. maxBound]) (WholeCollection (collectionIdentifier owner)) later
            let everything = "read add title tags state delete delegate inspect revoke"
                shown bearer scope permissions = do
                    response <- askForLink host bearer [("permission", permissions), ("scope", scope), ("days", "7")]
                    _ <- newLink bearer response
                    let page = parsePage (exchangeBody response)
                    pure (map content (elements ["h1", "title"] page), map content (elements ["li"] page), [content note | note <- drop 1 (elements ["p"] page), attribute "class" note /= Just "quiet"])
                collection = shown (ownerToken owner) "collection"
                oneArticle = shown (ownerToken owner) (encodeUtf8 (renderArticleId target))
                can = "Whoever has the link can"
                deletion = "Without reading, deleting only works for articles that someone knows from another link."
                further = "create further links, which can’t do more than this one"
                aboutCollection = ["New link to the collection - Eselsohr", "New link to the collection"]
                aboutArticle = ["New link to one article - Eselsohr", "New link to one article"]
            collection everything >>= (@?= (aboutCollection, ["read all articles with their tags, also those added later", "add articles", "mark articles as read or unread, for everyone", "change titles", "change tags", "delete articles permanently", further], [can]))
            oneArticle everything >>= (@?= (aboutArticle, ["read the article and its tags", "mark the article as read or unread, for everyone", "change the title of the article", "change the tags of the article", "delete the article permanently", "create further links to the article, which can’t do more than this one"], [can]))
            forM_ [("read", ["read all articles with their tags, also those added later"], []), ("add", ["add articles"], []), ("add title state", ["add articles"], ["To mark articles as read or change titles, the link also has to allow reading."]), ("delete", ["delete articles permanently"], [deletion]), ("add delegate", ["add articles", further], [])] $ \(permission, texts, notes) ->
                collection permission >>= (@?= (aboutCollection, texts, can : notes))
            oneArticle "delete tags title state" >>= (@?= (aboutArticle, ["delete the article permanently"], [can, "To mark the article as read, change its title, or change its tags, the link also has to allow reading."]))
            oneArticle "delete state" >>= (@?= (aboutArticle, ["delete the article permanently"], [can, "To mark the article as read, the link also has to allow reading."]))
            forM_ [(collection "inspect revoke", []), (collection "delegate", []), (oneArticle "add delegate", []), (collection "title", ["To change titles, the link also has to allow reading."]), (collection "state", ["To mark articles as read, the link also has to allow reading."])] $ \(page, notes) ->
                page >>= \(_, texts, shownNotes) -> (texts, shownNotes) @?= ([], "Whoever has the link can do nothing with it." : notes)

            limited <- foldM (\bearer _ -> askForLink host bearer [("permission", everything), ("scope", "collection"), ("days", "7")] >>= newLink bearer) holder [2, 3 :: Int]
            shown limited "collection" "read delegate inspect revoke" >>= (@?= (aboutCollection, ["read all articles with their tags, also those added later"], [can]))
        , testCase "the page with a new one-time link says so, and that the holder has to leave the only opening to someone else" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Target" "https://example.com/target" (day 0)
            forM_ [("collection", "read", "New one-time link to the collection", "Whoever opens the link can"), (encodeUtf8 (renderArticleId target), "read", "New one-time link to one article", "Whoever opens the link can"), ("collection", "title", "New one-time link to the collection", "Whoever opens the link can do nothing with it.")] $ \(scope, permission, heading, whoever) -> do
                response <- askForLink host (ownerToken owner) [("permission", permission), ("scope", scope), ("days", "7"), ("one-time", "yes")]
                let page = parsePage (exchangeBody response)
                    notice = Text.concat [content part | Element _ [("class", "notice")] parts <- elements ["div"] page, part@(Content _) <- parts]
                map content (elements ["h1"] page) @?= [heading]
                notice @?= "Copy this link now. Eselsohr doesn’t store it and can’t show it again. Only the first person who opens it gets access, so don’t try it out here."
                assertBool (Text.unpack whoever) (whoever `elem` map content (elements ["p"] page))
        , testCase "the page with a new link says how many articles it can add if this is limited, and that no further link can" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Target" "https://example.com/target" (day 0)
            let counted = "Adding an article that the collection already contains counts too."
                deletion = "Without reading, deleting only works for articles that someone knows from another link."
                reading = "read all articles with their tags, also those added later"
                cases =
                    [ ("collection", "read add", "1", [reading, "add at most 1 more article"], [])
                    , ("collection", "add", "1000", ["add at most 1000 more articles"], [counted])
                    , ("collection", "add delete delegate", "2", ["add at most 2 more articles", "delete articles permanently", "create further links, which can’t add articles or do more than this one"], [deletion, counted])
                    , ("collection", "add delegate inspect revoke", "2", ["add at most 2 more articles"], [counted])
                    , ("collection", "read", "2", [reading], [])
                    , (encodeUtf8 (renderArticleId target), "add delete delegate", "2", ["delete the article permanently", "create further links to the article, which can’t do more than this one"], [])
                    ]
            forM_ cases $ \(scope, permissions, number, texts, notes) -> do
                response <- askForLink host (ownerToken owner) [("permission", permissions), ("scope", scope), ("days", "7"), ("additions", number)]
                _ <- newLink (ownerToken owner) response
                let page = parsePage (exchangeBody response)
                (map content (elements ["li"] page), [content note | note <- drop 1 (elements ["p"] page), attribute "class" note /= Just "quiet"]) @?= (texts, "Whoever has the link can" : notes)
        , testCase "the page with a new link promises exactly what the link’s own page offers, with and without a limit of additions" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Target" "https://example.com/target" (day 0)
            forM_ [(permissions, scope, number) | permissions <- subsequences ["read", "add", "title", "tags", "state", "delete", "delegate inspect revoke"], scope <- ["collection", encodeUtf8 (renderArticleId target)], number <- ["", "3"]] $ \choice@(permissions, scope, number) -> do
                response <- askForLink host (ownerToken owner) ([("permission", permission) | permission <- permissions] <> [("scope", scope), ("days", "7"), ("additions", number)])
                own <- newLink (ownerToken owner) response >>= answerOf host . pageRequest
                let says text = ByteString.isInfixOf text . exchangeBody
                    -- The page of such a link can’t name an article, but a request with an identifier from another link deletes or shares it.
                    unseen = scope == "collection" && "delete" `elem` permissions
                (choice, says "can do nothing with it" response) @?= (choice, says "This link offers no actions on this page." own && not unseen)
                (choice, says "<li>create further links" response) @?= (choice, says ">Share this " own || unseen && "delegate inspect revoke" `elem` permissions)
                (choice, says "<li>add articles" response, says "<li>add at most 3 more articles" response) @?= (choice, says "/add" own && number == "", says "This link can add at most 3 more articles." own)
        , testCase "the page with a new link shows its name as text, of unknown language and direction" . withCollections $ \_ host -> do
            owner <- newCollection host
            let named fields = do
                    page <- parsePage . exchangeBody <$> askForLink host (ownerToken owner) (collectionRequest <> fields)
                    pure [(attribute "lang" name, attribute "dir" name, content name) | (label, name) <- zip <*> drop 1 $ elements ["p"] page, content label == "Its name:"]
            named [("name", encodeUtf8 " <b>Book</b> &amp; \x2069\x202e club ")] >>= (@?= [(Just "", Just "auto", "<b>Book</b> &amp; \x2069\x202e club")])
            mapM named [[], [("name", " ")]] >>= (@?= [[], []])
        , testCase "a link that would outlive the presented one shows the deadline of both" . withCollections $ \_ host -> do
            owner <- newCollection host
            holder <- addGrant owner 1 (Set.fromList [ReadArticles, Delegate]) (WholeCollection (collectionIdentifier owner)) (addUTCTime 3600 (day 3))
            response <- askForLink host{hostClock = pure (day 0)} holder collectionRequest
            assertContains (exchangeBody response) "The link expires within 4 days, on 2026-01-04 at 01:00 UTC."
        , testCase "the way back and the page of a refused request keep the list and its page" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 120])
            let ask fields = do
                    request <- formRequest (ownerToken owner) "link" (renderSimpleQuery False fields)
                    answerOf host request{queryString = [("all", Nothing), ("page", Just "2"), ("goto", Just "https://evil.example")]}
            refused <- ask [("scope", "123e4567-e89b-42d3-a456-426614174009"), ("days", "7")]
            exchangeStatus refused @?= 409
            assertContains (exchangeBody refused) "All articles, page 2 of 3"
            response <- ask collectionRequest
            [attribute "href" link | nav <- elements ["nav"] (parsePage (exchangeBody response)), link <- elements ["a"] [nav]] @?= [Just ("/b/" <> ownerToken owner <> "?all&page=2")]
        , testCase "a request beyond the presented link gets the invalid-link page and stores nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Target" "https://example.com/target" (day 0)
            other <- addArticle owner "123e4567-e89b-42d3-a456-426614174003" "Other" "https://example.com/other" (day 0)
            let whole = WholeCollection (collectionIdentifier owner)
                allBut permission = Set.delete permission (Set.fromList [minBound .. maxBound])
                scopedTo article = [("permission", "read"), ("scope", encodeUtf8 (renderArticleId article)), ("days", "7")]
            unknown <- unknownPage host owner
            withoutDelegate <- addGrant owner 1 (allBut Delegate) whole later
            withoutRead <- addGrant owner 2 (allBut ReadArticles) whole later
            limited <- addGrant owner 3 (Set.fromList [minBound .. maxBound]) (OneArticle (collectionIdentifier owner) target) later
            expired <- addGrant owner 4 (Set.fromList [minBound .. maxBound]) whole (day 0)
            contributor <- addGrant owner 5 (Set.fromList [AddArticles, Delegate]) whole later
            stranger <- unknownBearer owner

            before <- storedGrants owner
            forM_ [(withoutDelegate, collectionRequest), (withoutRead, collectionRequest), (withoutRead, scopedTo target), (contributor, ("permission", "add") : collectionRequest), (limited, collectionRequest), (limited, scopedTo other), (expired, collectionRequest), (stranger, collectionRequest)] $ \(bearer, fields) ->
                askForLink host bearer fields >>= assertSameResponse unknown
            holdWriteLock owner . forM_ [withoutDelegate, expired, stranger] $ \bearer ->
                askForLink host bearer collectionRequest >>= assertSameResponse unknown
            storedGrants owner >>= (@?= before)
            askForLink host limited (scopedTo target) >>= (@?= 200) . exchangeStatus
        , testCase "a link that can do nothing issues none, so it can’t use up the places for links" . withCollections $ \_ host -> do
            owner <- newCollection host
            target <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Target" "https://example.com/target" (day 0)
            unknown <- unknownPage host owner
            let article = encodeUtf8 (renderArticleId target)
            forM_ [("delegate inspect revoke", "collection"), ("title tags state delegate", "collection"), ("add title tags state delegate", article)] $ \(permissions, scope) -> do
                useless <- askForLink host (ownerToken owner) [("permission", permissions), ("scope", scope), ("days", "7")]
                assertContains (exchangeBody useless) "Whoever has the link can do nothing with it."
                bearer <- newLink (ownerToken owner) useless
                before <- storedGrants owner
                forM_ [(chosen, reached) | chosen <- ["", "delegate"], reached <- ["collection", article]] $ \(chosen, reached) ->
                    askForLink host bearer ([("permission", chosen) | chosen /= ""] <> [("scope", reached), ("days", "7")]) >>= assertSameResponse unknown
                storedGrants owner >>= (@?= before)
        , testCase "a link that could only pass on additions issues links exactly if these have no limit" . withCollections $ \_ host -> do
            owner <- newCollection host
            unknown <- unknownPage host owner
            let below bearer chosen = askForLink host bearer (map ("permission",) chosen <> [("scope", "collection"), ("days", "7")])
                contributor number = askForLink host (ownerToken owner) [("permission", "add delegate inspect revoke"), ("scope", "collection"), ("days", "7"), ("additions", number)] >>= newLink (ownerToken owner)
            unlimited <- contributor ""
            below unlimited ["add"] >>= (@?= 200) . exchangeStatus

            limited <- contributor "3"
            before <- storedGrants owner
            forM_ [[], ["delegate"], ["add"]] $ below limited >=> assertSameResponse unknown
            storedGrants owner >>= (@?= before)
        , testCase "a link at the last depth issues nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            let ask bearer = askForLink host bearer [("permission", "read delegate"), ("scope", "collection"), ("days", "7")]
                descend bearer = ask bearer >>= newLink bearer
            fourth <- descend (ownerToken owner) >>= descend >>= descend >>= descend
            before <- storedGrants owner
            unknown <- unknownPage host owner
            ask fourth >>= assertSameResponse unknown
            storedGrants owner >>= (@?= before)
        , testCase "a link that expires during its request gets the invalid-link page" . withCollections $ \_ host -> do
            owner <- newCollection host
            holder <- addGrant owner 1 (Set.fromList [ReadArticles, Delegate]) (WholeCollection (collectionIdentifier owner)) (day 1)
            clock <- clockWithSamples 1 (day 0) (day 1)
            before <- storedGrants owner
            unknown <- unknownPage host owner
            askForLink host{hostClock = clock} holder collectionRequest >>= assertSameResponse unknown
            storedGrants owner >>= (@?= before)
        , testCase "a missing or malformed field gives 400 and stores nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            before <- storedGrants owner
            forM_ malformed $ \fields -> do
                response <- askForLink host (ownerToken owner) fields
                (fields, exchangeStatus response) @?= (fields, 400)
            storedGrants owner >>= (@?= before)
        , testCase "a link to a missing article gives 409 with the page of the holder" . withCollections $ \_ host -> do
            owner <- newCollection host
            _ <- addArticle owner "123e4567-e89b-42d3-a456-426614174002" "Remaining" "https://example.com/remaining" (day 0)
            issuer <- addGrant owner 1 (Set.fromList [AddArticles, Delegate]) (WholeCollection (collectionIdentifier owner)) later
            before <- storedGrants owner
            forM_ [(ownerToken owner, assertContains), (issuer, assertMissing)] $ \(bearer, assertListed) -> do
                response <- askForLink host bearer [("scope", "123e4567-e89b-42d3-a456-426614174009"), ("days", "7")]
                exchangeStatus response @?= 409
                assertContains (exchangeBody response) "The article for the new link no longer exists, so no link was created."
                assertListed (exchangeBody response) "Remaining"
            storedGrants owner >>= (@?= before)
        , testCase "a holder can’t use the last places, which are left to the owner" . withCollections $ \_ host -> do
            owner <- newCollection host
            holder <- addGrant owner 1 (Set.fromList [ReadArticles, Delegate]) (WholeCollection (collectionIdentifier owner)) later
            let refused bearer = do
                    before <- storedGrants owner
                    response <- askForLink host bearer collectionRequest
                    exchangeStatus response @?= 409
                    storedGrants owner >>= (@?= before)
                    assertContains (exchangeBody response) "This collection has no place for another link, so none was created. It accepts links again once enough others have been revoked. Expired links count too."
            addLinks owner 898
            refused holder
            askForLink host (ownerToken owner) collectionRequest >>= (@?= 200) . exchangeStatus
            addLinks owner 99
            refused (ownerToken owner)
        ]
  where
    collectionRequest = [("permission", "read"), ("scope", "collection"), ("days", "7")]
    malformed =
        [ []
        , [("permission", "read"), ("days", "7")]
        , [("permission", "read"), ("scope", "collection")]
        , [("permission", "read"), ("scope", ""), ("days", "7")]
        , [("permission", "read"), ("scope", "collection"), ("scope", "123e4567-e89b-42d3-a456-426614174002"), ("days", "7")]
        , [("permission", "read"), ("scope", "collection"), ("days", "7"), ("days", "1")]
        , [("permission", "read"), ("scope", "Collection"), ("days", "7")]
        , [("permission", "read"), ("scope", "123E4567-e89b-42d3-a456-426614174002"), ("days", "7")]
        , [("permission", "owner"), ("scope", "collection"), ("days", "7")]
        , [("permission", "read"), ("permission", ""), ("scope", "collection"), ("days", "7")]
        , [("permission", "read"), ("scope", "collection"), ("days", "7"), ("name", "a\NUL")]
        , [("permission", "read"), ("scope", "collection"), ("days", "7"), ("name", "a"), ("name", "b")]
        , [("permission", "read"), ("scope", "collection"), ("days", "7"), ("one-time", "")]
        , [("permission", "read"), ("scope", "collection"), ("days", "7"), ("one-time", "yes"), ("one-time", "yes")]
        ]
            <> [("permission", "add") : ("scope", "collection") : ("days", "7") : map ("additions",) numbers | numbers <- [["0"], ["1001"], ["-1"], ["1.5"], [" 3"], ["three"], ["18446744073709551617"], ["3", "3"], ["", "3"]]]
            <> [[("permission", "read"), ("scope", "collection"), ("days", days)] | days <- ["", "0", "-1", "1.5", " 7", "7 ", "7 days", "36501", "18446744073709551617"]]

askForLink :: CollectionHost -> Text -> [(ByteString, ByteString)] -> IO Exchange
askForLink host bearer fields = formRequest bearer "link" (renderSimpleQuery False fields) >>= answerOf host

-- | The new bearer on the page with a new link, whose only links are the new one and the one back to the page of the presented bearer.
newLink :: Text -> Exchange -> IO Text
newLink presented response = do
    let page = parsePage (exchangeBody response)
        origin = "https://eselsohr.example/b/"
    case [(address, content link) | link <- elements ["a"] page, Just address <- [attribute "href" link]] of
        [(address, shown), (back, _)] | Just bearer <- Text.stripPrefix origin address -> do
            (shown, Text.takeWhile (/= '#') back) @?= (address, "/b/" <> presented)
            externalLinks page @?= [(address, Just "noreferrer")]
            filter (ByteString.isInfixOf (encodeUtf8 (secretOf bearer)) . snd) (exchangeHeaders response) @?= []
            let bearers = Text.breakOnAll "/b/" (decodeUtf8 (exchangeBody response))
            [Text.take (Text.length bearer) (Text.drop 3 found) | (_, found) <- bearers] @?= [bearer, bearer, presented]
            pure bearer
        links -> assertFailure ("unexpected links: " <> show links)

unknownPage :: CollectionHost -> Collection -> IO Exchange
unknownPage host owner = unknownBearer owner >>= answerOf host . pageRequest

secretOf :: Text -> Text
secretOf = Text.takeWhileEnd (/= '.')
