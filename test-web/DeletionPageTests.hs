{- |
Module      : DeletionPageTests
Description : Tests of the page on which the owner deletes the collection

The pure tests read the rendered page as a tree of elements, and the other ones use real collections.
"FlowTests" submits the form as the page shows it.
-}
module DeletionPageTests (deletionPageTests) where

import Control.Monad (forM_, (>=>))
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (ArticleState (..), setReadState)
import Eselsohr.Capability (Permission (..))
import Eselsohr.Id (renderCollectionId)
import Eselsohr.Web.DeletionPage (renderDeletionPage)
import Holders
import Markup
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import WebFixtures
import Prelude hiding (until)

deletionPageTests :: TestTree
deletionPageTests = testGroup "Page that deletes the collection" [renderedTests, holderTests, submissionTests]

renderedTests :: TestTree
renderedTests =
    testGroup
        "Page"
        [ testCase "it says how many articles the collection contains, and what the deletion ends and doesn’t reach" $
            forM_ [(0, "no articles"), (1, "1 article"), (2, "2 articles"), (5000, "5000 articles")] $ \(count, articles) ->
                contents ["p"] (rendered False count)
                    @?= [ "This collection contains " <> articles <> "."
                        , "Deleting it removes every article permanently and ends every link to it, including the one that you are using."
                        , "Backups of the server can still contain the collection."
                        ]
        , testCase "the form posts a required confirmation to the address of the page" $ do
            let page = rendered False 2
            [(attribute "method" form, attribute "action" form, contents ["button"] [form]) | form <- elements ["form"] page]
                @?= [(Just "post", Just "/b/token/delete-collection", ["Delete collection"])]
            [(attribute "type" field, attribute "name" field, attribute "value" field, isJust (attribute "required" field), isJust (attribute "checked" field), [Text.strip (content label) | label@(Element "label" _ _) <- around]) | (field, around) <- elementsIn ["input"] page]
                @?= [(Just "checkbox", Just "confirm", Just "yes", True, False, ["Delete the collection with all its articles permanently"])]
            [(attribute "href" link, content link) | link <- elements ["a"] page] @?= [(Just "/b/token", "Back to your page")]
        , testCase "a missing confirmation is named in the title and at the checkbox" $ do
            let state unconfirmed =
                    let page = rendered unconfirmed 2
                     in (contents ["title"] page, [(isJust (attribute "aria-invalid" field), map content (described page field)) | field <- elements ["input"] page], [content shown | shown <- allElements page, attribute "class" shown == Just "error"])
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
        [ testCase "only the owner finds the page, and every other holder gets its own page there" . forM_ [Unread, Read] $ \state -> withOwner $ \owner -> do
            store owner (map (setReadState state . numberedArticle) [1 .. 60])
            open owner >>= (@?= ["/b/" <> bearerOf owner <> "/delete-collection"]) . offered
            page <- openAt owner "/delete-collection"
            assertStatus 200 page
            contents ["h1"] (pageOf page) @?= ["Delete this collection"]
            page `contains` ["This collection contains 60 articles."]

            others <- lesserHolders owner
            forM_ others $ \holder -> do
                own <- open holder
                assertStatus 200 own
                offered own @?= []
                openAt holder "/delete-collection" >>= assertSameResponse own
        , testCase "the page is the same for each list and page number, and opening it deletes nothing and reports no problem" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 60])
            plain <- openAt owner "/delete-collection"
            plain `lacks` ["Nothing was deleted"]
            unchanged owner . forM_ ["?page=2", "?all&page=9", "?confirm=yes"] $ \query ->
                openAt owner ("/delete-collection" <> query) >>= assertSameResponse plain
        ]

submissionTests :: TestTree
submissionTests =
    testGroup
        "Submissions"
        [ testCase "a deletion ends every link to the collection, and changes no other collection" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 60])
            others <- lesserHolders owner
            neighbor <- anotherOwner owner
            store neighbor (map numberedArticle [1 .. 3])

            unchanged neighbor (submit owner "delete-collection" [("confirm", "yes")] >>= assertRedirect "/deleted/collection")
            forM_ (owner : others) $ \holder -> do
                forM_ ["", "/link", "/links", "/delete-collection"] $ openAt holder >=> assertDenied
                submit holder "add" [("url", "https://example.com/"), ("title", "New")] >>= assertDenied
                submit holder "link" [("permission", "read"), ("scope", "collection"), ("days", "7")] >>= assertDenied
                forM_ [[("confirm", "yes")], []] $ submit holder "delete-collection" >=> assertDenied
            open neighbor >>= assertStatus 200
        , testCase "a missing confirmation shows the page with a message, and deletes nothing" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 3])
            unchanged owner . forM_ [[], [("other", "yes")], [("Confirm", "yes")]] $ \fields -> do
                rejected <- submit owner "delete-collection" fields
                assertStatus 422 rejected
                rejected `contains` ["Nothing was deleted", "This collection contains 3 articles."]
        , testCase "a repeated or unknown confirmation deletes nothing" . withOwner $ \owner ->
            unchanged owner . forM_ ["confirm=", "confirm", "confirm=no", "confirm=Yes", "confirm=yes+", "confirm=yes%FF", "confirm=yes&confirm=yes", "confirm=no&confirm=yes"] $
                submitBody owner "delete-collection" >=> assertStatus 400
        , testCase "every other holder is denied, whether it confirms or not, and also while another connection writes" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 3])
            others <- lesserHolders owner
            expired <- addLink owner (permitting everything){until = day 0}
            unknown <- stranger owner
            unchanged owner . forM_ (unknown : expired : others) $ \holder -> do
                forM_ [[("confirm", "yes")], []] $ submit holder "delete-collection" >=> assertDenied
                holdWriteLock (collectionOf owner) (submit holder "delete-collection" [("confirm", "yes")]) >>= assertDenied
        , testCase "a busy, read-only, or corrupt collection is not deleted" . withOwner $ \visitor -> do
            store visitor (map numberedArticle [1 .. 3])
            (logMessage, logged) <- capturingMessages
            let owner = visitor{serverOf = application logMessage}
                confirmed = submit owner "delete-collection" [("confirm", "yes")]
                named problem = "Collection " <> renderCollectionId (collectionIdentifier (collectionOf owner)) <> " " <> problem <> "."
            unchanged owner . forM_ [holdExclusive, holdWriteLock] $ \hold ->
                hold (collectionOf owner) confirmed >>= assertBusy
            logged >>= (@?= [])

            damage (collectionOf owner) "CREATE TRIGGER reject_deletion BEFORE DELETE ON article BEGIN SELECT RAISE(ABORT, 'rejected'); END"
            unchanged owner (confirmed >>= assertStatus 500)
            damage (collectionOf owner) "DELETE FROM collection_meta"
            confirmed >>= assertStatus 500
            logged >>= (@?= [named "is unavailable", named "has corrupt data"])
        , testCase "a damaged article prevents the page with the number, but not a confirmed submission" . withOwner $ \owner -> do
            corruptArticle (collectionOf owner) "123e4567-e89b-42d3-a456-426614174002" (day 1)
            openAt owner "/delete-collection" >>= assertStatus 500
            submit owner "delete-collection" [] >>= assertStatus 500
            submit owner "delete-collection" [("confirm", "yes")] >>= assertStatus 303
            open owner >>= assertDenied
        ]

-- | Holders with every permission, with all but the one to create links, with one that only reads, and with every permission on an article.
lesserHolders :: Holder -> IO [Holder]
lesserHolders owner =
    mapM
        (addLink owner)
        [ permitting everything
        , permitting (allBut [Delegate])
        , permitting [ReadArticles]
        , (permitting everything){onlyFor = Just (numberedArticle 1)}
        ]

offered :: Exchange -> [Text]
offered = filter ("/delete-collection" `Text.isInfixOf`) . mapMaybe (attribute "href") . elements ["a"] . pageOf
