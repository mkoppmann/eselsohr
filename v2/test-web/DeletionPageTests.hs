{- |
Module      : DeletionPageTests
Description : Tests of the page on which the owner deletes the collection

The pure tests read the rendered page as a tree of elements.
The other tests use real collections: who sees the page, which submissions delete the collection, what every link receives afterward, and that nothing else is deleted.
"FlowTests" submits the form as the page shows it.
-}
module DeletionPageTests (deletionPageTests) where

import Control.Monad (forM, forM_, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Maybe (isJust, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (Article (..), ArticleState (..), setReadState)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Id (renderCollectionId)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Web.DeletionPage (renderDeletionPage)
import Markup
import Network.Wai (Request, defaultRequest, pathInfo, queryString)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import WebFixtures

deletionPageTests :: TestTree
deletionPageTests = testGroup "Page that deletes the collection" [renderedTests, holderTests, submissionTests]

renderedTests :: TestTree
renderedTests =
    testGroup
        "Page"
        [ testCase "it says how many articles the collection contains, and what the deletion ends and doesn’t reach" $
            forM_ [(0, "no articles"), (1, "1 article"), (2, "2 articles"), (5000, "5000 articles")] $ \(count, articles) ->
                map content (elements ["p"] (rendered False count))
                    @?= [ "This collection contains " <> articles <> "."
                        , "Deleting it removes every article permanently and ends every link to it, including the one that you are using."
                        , "Backups of the server can still contain the collection."
                        ]
        , testCase "the form posts a required confirmation to the address of the page" $ do
            let page = rendered False 2
            [(attribute "method" form, attribute "action" form, map content (elements ["button"] [form])) | form <- elements ["form"] page]
                @?= [(Just "post", Just "/b/token/delete-collection", ["Delete collection"])]
            [(attribute "type" field, attribute "name" field, attribute "value" field, isJust (attribute "required" field), isJust (attribute "checked" field), [Text.strip (content label) | label@(Element "label" _ _) <- around]) | (field, around) <- elementsIn ["input"] page]
                @?= [(Just "checkbox", Just "confirm", Just "yes", True, False, ["Delete the collection with all its articles permanently"])]
            [(attribute "href" link, content link) | link <- elements ["a"] page] @?= [(Just "/b/token", "Back to your page")]
        , testCase "a missing confirmation is named in the title and at the checkbox" $ do
            let state unconfirmed =
                    let page = rendered unconfirmed 2
                     in (map content (elements ["title"] page), [(isJust (attribute "aria-invalid" field), map content (described page field)) | field <- elements ["input"] page], [content shown | shown <- allElements page, attribute "class" shown == Just "error"])
            state False @?= (["Delete this collection - Eselsohr"], [(False, [])], [])
            state True @?= (["Not deleted: Delete this collection - Eselsohr"], [(True, [message])], [message])
        ]
  where
    rendered unconfirmed = parsePage . LazyByteString.toStrict . renderDeletionPage "token" unconfirmed
    message = "Nothing was deleted, because this confirmation was missing."

holderTests :: TestTree
holderTests =
    testGroup
        "Holders"
        [ testCase "only the owner finds the page, and every other holder gets its own page there" . withCollections $ \_ host -> forM_ [Unread, Read] $ \state -> do
            owner <- newCollection host
            addArticles owner (map (setReadState state . numberedArticle) [1 .. 60])
            delegates <- holders owner
            ownerPage' <- send host (pageRequest (ownerToken owner))
            offered ownerPage' @?= ["/b/" <> ownerToken owner <> "/delete-collection"]
            deletion <- send host (deletionRequest (ownerToken owner))
            (exchangeStatus deletion, map content (elements ["h1"] (parsePage (exchangeBody deletion)))) @?= (200, ["Delete this collection"])
            assertContains (exchangeBody deletion) "This collection contains 60 articles."
            forM_ delegates $ \bearer -> do
                page <- send host (pageRequest bearer)
                exchangeStatus page @?= 200
                offered page @?= []
                send host (deletionRequest bearer) >>= assertSameResponse page
        , testCase "the page is the same for each list and page number, and opening it deletes nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 60])
            plain <- send host (deletionRequest (ownerToken owner))
            withUnchangedPage host owner . forM_ [[("page", Just "2")], [("all", Nothing), ("page", Just "9")], [("confirm", Just "yes")]] $ \query ->
                send host (deletionRequest (ownerToken owner)){queryString = query} >>= assertSameResponse plain
        ]

submissionTests :: TestTree
submissionTests =
    testGroup
        "Submissions"
        [ testCase "a deletion ends every link to the collection, and changes no other collection" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 60])
            delegates <- holders owner
            neighbor <- newCollection host
            addArticles neighbor (map numberedArticle [1 .. 3])
            reference <- send host (pageRequest "v2.malformed")

            withUnchangedPage host neighbor $ do
                deleted <- submit ignoreMessages host (ownerToken owner) "confirm=yes"
                (exchangeStatus deleted, lookup "Location" (exchangeHeaders deleted), exchangeBody deleted) @?= (303, Just "/deleted/collection", "")
            receipt <- send host defaultRequest{pathInfo = ["deleted", "collection"]}
            assertContains (exchangeBody receipt) "Backups of the server can still contain it."
            assertContains (exchangeBody reference) "or what it led to was deleted."
            forM_ (ownerToken owner : delegates) $ \bearer -> do
                forM_ [[], ["link"], ["links"], ["delete-collection"]] $ \segments ->
                    send host defaultRequest{pathInfo = ["b", bearer] <> segments} >>= assertSameResponse reference
                forM_ [("add", "url=https%3A%2F%2Fexample.com%2F&title=New"), ("link", "permission=read&scope=collection&days=7"), ("delete-collection", "confirm=yes"), ("delete-collection", "")] $ \(action, body) ->
                    (formRequest bearer action body >>= send host) >>= assertSameResponse reference
        , testCase "a missing confirmation gives 422 with the page and a message, and deletes nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 3])
            withUnchangedPage host owner . forM_ ["", "other=yes", "Confirm=yes"] $ \body -> do
                rejected <- submit ignoreMessages host (ownerToken owner) body
                exchangeStatus rejected @?= 422
                mapM_ (assertContains (exchangeBody rejected)) ["Nothing was deleted", "This collection contains 3 articles."]
        , testCase "a repeated or unknown confirmation gives 400 and deletes nothing" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner [numberedArticle 1]
            withUnchangedPage host owner . forM_ ["confirm=", "confirm", "confirm=no", "confirm=Yes", "confirm=yes+", "confirm=yes%FF", "confirm=yes&confirm=yes", "confirm=no&confirm=yes"] $
                submit ignoreMessages host (ownerToken owner) >=> (@?= 400) . exchangeStatus
        , testCase "every other holder is denied, whether it confirms or not, and also while another connection writes" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 3])
            delegates <- holders owner
            unknown <- unknownBearer owner
            expired <- addGrant owner 9 everything (WholeCollection (collectionIdentifier owner)) (day 0)
            reference <- send host (pageRequest "v2.malformed")
            withUnchangedPage host owner . forM_ ((,) <$> (unknown : expired : delegates) <*> ["confirm=yes", ""]) $ \(bearer, body) ->
                submit ignoreMessages host bearer body >>= assertSameResponse reference
            holdWriteLock owner . forM_ (unknown : expired : delegates) $ \bearer ->
                submit ignoreMessages host bearer "confirm=yes" >>= assertSameResponse reference
            mapM_ (\bearer -> send host (pageRequest bearer) >>= (@?= 200) . exchangeStatus) delegates
        , testCase "a busy, read-only, or corrupt collection gives 503 or 500, and nothing is deleted" . withCollections $ \_ host -> do
            owner <- newCollection host
            addArticles owner (map numberedArticle [1 .. 3])
            (logMessage, logged) <- capturingMessages
            let confirmed = submit logMessage host (ownerToken owner) "confirm=yes"
                named problem = "Collection " <> renderCollectionId (collectionIdentifier owner) <> " " <> problem <> "."
            withUnchangedPage host owner . forM_ [holdExclusive, holdWriteLock] $ \hold -> do
                busy <- hold owner confirmed
                (exchangeStatus busy, lookup "Retry-After" (exchangeHeaders busy)) @?= (503, Just "1")
            logged >>= (@?= [])

            damage owner "CREATE TRIGGER reject_deletion BEFORE DELETE ON article BEGIN SELECT RAISE(ABORT, 'rejected'); END"
            withUnchangedPage host owner (confirmed >>= (@?= 500) . exchangeStatus)
            damage owner "DELETE FROM collection_meta"
            confirmed >>= (@?= 500) . exchangeStatus
            logged >>= (@?= [named "is unavailable", named "has corrupt data"])
        , testCase "a damaged article prevents the page with the number, but not a confirmed submission" . withCollections $ \_ host -> do
            owner <- newCollection host
            corruptArticle owner "123e4567-e89b-42d3-a456-426614174002" (day 1)
            send host (deletionRequest (ownerToken owner)) >>= (@?= 500) . exchangeStatus
            submit ignoreMessages host (ownerToken owner) "" >>= (@?= 500) . exchangeStatus
            submit ignoreMessages host (ownerToken owner) "confirm=yes" >>= (@?= 303) . exchangeStatus
            send host (pageRequest (ownerToken owner)) >>= (@?= 404) . exchangeStatus
        ]

everything :: Set.Set Permission
everything = Set.fromList [minBound .. maxBound]

-- | A link with every permission, one that can’t have any below it, one that only reads, and one with every permission on an article.
holders :: Collection -> IO [Text]
holders owner = forM (zip [1 ..] grants) $ \(seed, (permissions, scope)) -> addGrant owner seed permissions scope later
  where
    whole = WholeCollection (collectionIdentifier owner)
    grants =
        [ (everything, whole)
        , (Set.delete Delegate everything, whole)
        , (Set.singleton ReadArticles, whole)
        , (everything, OneArticle (collectionIdentifier owner) (articleId (numberedArticle 1)))
        ]

-- | The addresses of the page that deletes the collection on another page.
offered :: Exchange -> [Text]
offered = filter ("/delete-collection" `Text.isInfixOf`) . mapMaybe (attribute "href") . elements ["a"] . parsePage . exchangeBody

deletionRequest :: Text -> Request
deletionRequest bearer = (pageRequest bearer){pathInfo = ["b", bearer, "delete-collection"]}

send :: CollectionHost -> Request -> IO Exchange
send host = runApplication (application ignoreMessages host)

submit :: (Text -> IO ()) -> CollectionHost -> Text -> ByteString -> IO Exchange
submit logMessage host bearer body = formRequest bearer "delete-collection" body >>= runApplication (application logMessage host)
