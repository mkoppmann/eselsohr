{- |
Module      : PageTests
Description : Tests of the pure bearer page

The tests render the page for grant descriptions directly and check which sections appear: the add form only for whole-collection AddArticles, articles only with ReadArticles, title and read-state forms only with ReadArticles and their own permission, a deletion form with DeleteArticles for each listed article or for the one article of a grant without ReadArticles, a message for empty collections, the neutral text when nothing is permitted, and the deadline of an expiring grant.
For every set of permissions and both scopes, they compare the checks for these forms with the operation policy.
They also check the submission notice, the submitted values and messages of additions and edits that were not applied, and the decoding and validation of the forms.
-}
module PageTests (pageTests) where

import Control.Monad (forM_, void)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Either (isRight)
import Data.List (subsequences)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Time (UTCTime (..), fromGregorian)
import Eselsohr.Article (ArticleState (..), mkTitle, newArticle, setReadState)
import Eselsohr.Authorization (Operation (..), decide)
import Eselsohr.Capability (GrantSnapshot (..), Permission (..), Permissions, Scope (..), validateChain)
import Eselsohr.Id (ArticleId, CollectionId, parseArticleId, parseCapabilityId, parseCollectionId)
import Eselsohr.Store (GrantView (..), Revised (..), Revision (..))
import Eselsohr.Web.Form (AddInput (..), AddProblem (..), RejectedEdit (..), StateInput (..), TitleInput (..), TitleProblem (..), decodeAddForm, decodeDeleteForm, decodeStateForm, decodeTitleForm, validateAdd)
import Eselsohr.Web.Page (PageExtras (..), mayAddArticles, mayChangeReadState, mayChangeTitle, mayDeleteArticle, plainPage, renderBearerPage)
import Eselsohr.Web.View (Filter (..), View (..))
import Eselsohr.WebUrl (parseWebUrl)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import WebFixtures

pageTests :: TestTree
pageTests =
    testGroup
        "Bearer page sections"
        [ testCase "whole-collection AddArticles shows the add form" $ do
            let html = render (GrantView (Set.singleton AddArticles) whole Nothing) Nothing
            assertContains html "action=\"/b/token/add\""
            mapM_ (assertMissing html) ["<li", "No articles yet."]
        , testCase "AddArticles on one article shows no add form" $ do
            let html = render (GrantView (Set.fromList [AddArticles, ChangeTitles]) oneArticle Nothing) Nothing
            assertMissing html "<form"
            assertContains html "This link offers no actions on this page."
        , testCase "an empty readable collection says so" $ do
            let html = render (GrantView (Set.singleton ReadArticles) whole Nothing) (Just [])
            assertContains html "No articles yet."
            assertMissing html "<form"
            assertMissing html "This link offers no actions"
        , testCase "a grant without permissions shows the neutral text" $
            assertContains (render (GrantView Set.empty whole Nothing) Nothing) "This link offers no actions on this page."
        , testCase "the submission notice and a failed submission's values and messages" $ do
            let adder = GrantView (Set.singleton AddArticles) whole Nothing
                input = AddInput "\"><script>" "<b>title</b>" [InvalidUrl, InvalidTitle]
                notice = LazyByteString.toStrict (renderBearerPage "token" plainPage{extrasSubmitted = True} adder Nothing)
                rejected = LazyByteString.toStrict (renderBearerPage "token" plainPage{extrasInput = input} adder Nothing)
            assertContains notice "Your article was submitted."
            assertMissing rejected "Your article was submitted."
            assertContains rejected "The URL must be"
            assertContains rejected "The title must"
            assertContains rejected "value=\"&quot;&gt;&lt;script&gt;\""
            assertContains rejected "value=\"&lt;b&gt;title&lt;/b&gt;\""
            assertMissing rejected "<script"
        , testCase "a URL that the collection already contains has its own message at the add form" $ do
            let html = LazyByteString.toStrict (renderBearerPage "token" plainPage{extrasInput = AddInput "https://example.com/" "Submitted" [StoredUrl]} (GrantView (Set.fromList [ReadArticles, AddArticles]) whole Nothing) (Just [listed]))
            mapM_ (assertContains html) ["This collection already contains an article with this URL, so nothing was added. The article keeps its title.", "value=\"https://example.com/\"", "value=\"Submitted\"", ">Listed</a>"]
            mapM_ (assertMissing html) ["Your article was submitted.", "The URL must be", "The title must"]
        , testCase "form decoding ignores other fields and rejects non-UTF-8 text" $ do
            decodeAddForm "url=https%3A%2F%2Fexample.com%2F&title=A+title&_method=DELETE&goto=https%3A%2F%2Fevil.example" @?= Just ("https://example.com/", "A title")
            decodeAddForm "title=Only" @?= Just ("", "Only")
            decodeAddForm "url=%FF&title=x" @?= Nothing
        , testCase "only ampersands separate form fields" $ do
            decodeAddForm "url=https://example.com/a;b?c=d&title=One;+two" @?= Just ("https://example.com/a;b?c=d", "One; two")
            decodeAddForm "url=a%26b&title=c%3Bd" @?= Just ("a&b", "c;d")
        , testCase "validation reports every failing field and trims the URL" $ do
            void (validateAdd " https://example.com/ " "A title") @?= Right ()
            void (validateAdd "" "") @?= Left [InvalidUrl, InvalidTitle]
            void (validateAdd "ftp://example.com/" "A title") @?= Left [InvalidUrl]
            void (validateAdd "https://example.com/" (Text.replicate 501 "a")) @?= Left [InvalidTitle]
        , testCase "ReadArticles and ChangeTitles show a title form for each article" $ do
            let editor = Set.fromList [ReadArticles, ChangeTitles]
                html = render (GrantView editor whole Nothing) (Just [listed])
            assertContains html "action=\"/b/token/title#123e4567-e89b-42d3-a456-426614174002\""
            assertContains html "name=\"article\" value=\"123e4567-e89b-42d3-a456-426614174002\""
            assertContains html "name=\"revision\" value=\"3\""
            assertContains html "name=\"title\""
            assertContains html "value=\"Listed\""
            assertMissing (render (GrantView (Set.singleton ReadArticles) whole Nothing) (Just [listed])) "<form"
        , testCase "ReadArticles and ChangeReadState show a form with the opposite state of each article" $ do
            let page state = render (GrantView (Set.fromList [ReadArticles, ChangeReadState]) oneArticle Nothing) (Just [listed{revisedValue = setReadState state (revisedValue listed)}])
                unread = page Unread
                read' = page Read
            forM_ [unread, read'] $ \html -> do
                assertContains html "action=\"/b/token/state\""
                assertContains html "name=\"article\" value=\"123e4567-e89b-42d3-a456-426614174002\""
                assertContains html "name=\"revision\" value=\"3\""
                assertMissing html "/b/token/title"
            assertContains unread "name=\"state\" value=\"read\""
            assertContains unread ">Mark as read</button>"
            assertContains read' "name=\"state\" value=\"unread\""
            assertContains read' ">Mark as unread</button>"
        , testCase "the checks for the forms agree with the operation policy for all permissions and scopes" $
            forM_ ((,) <$> map Set.fromList (subsequences [minBound .. maxBound]) <*> [whole, oneArticle]) $ \(permissions, scope) -> do
                let view = GrantView permissions scope Nothing
                    offered = mayAddArticles view : [may view target | target <- [article, otherArticle], may <- [mayChangeTitle, mayChangeReadState, mayDeleteArticle]]
                    operations = AddArticle collection : [operation collection target | target <- [article, otherArticle], operation <- [RenameArticle, ChangeArticleReadState, DeleteArticle]]
                (permissions, scope, offered) @?= (permissions, scope, map (permittedBy permissions scope) operations)
        , testCase "ReadArticles and DeleteArticles show a deletion form without a revision for each article" $ do
            let html = render (GrantView (Set.fromList [ReadArticles, DeleteArticles]) whole Nothing) (Just [listed])
            assertContains html "action=\"/b/token/delete\""
            assertContains html "name=\"article\" value=\"123e4567-e89b-42d3-a456-426614174002\""
            assertContains html ">Delete</button>"
            mapM_ (assertMissing html) ["name=\"revision\"", "/b/token/title", "/b/token/state"]
            assertMissing (render (GrantView (Set.fromList [ReadArticles, DeleteArticles]) oneArticle Nothing) (Just [listed])) "but not see it"
        , testCase "a listed article has one deletion form for each scope and state, also beside a rejected edit" $ do
            let deleter = GrantView (Set.fromList [ReadArticles, ChangeTitles, DeleteArticles])
                rejected = RejectedTitle (TitleInput article (Revision 1) "Submitted") TitleStale
            forM_ ((,,) <$> [whole, oneArticle] <*> [Unread, Read] <*> [Nothing, Just rejected]) $ \(scope, state, rejection) -> do
                let shown = listed{revisedValue = setReadState state (revisedValue listed)}
                    html = renderBearerPage "token" plainPage{extrasView = View Everything 1, extrasRejected = rejection} (deleter scope Nothing) (Just [shown])
                Text.count "/b/token/delete" (decodeUtf8 (LazyByteString.toStrict html)) @?= 1
        , testCase "DeleteArticles without Read shows a deletion form only for the article of its scope" $ do
            let blind = Set.delete ReadArticles (Set.fromList [minBound .. maxBound])
                scoped = render (GrantView blind oneArticle Nothing) Nothing
            assertContains scoped "This link lets you delete one article, but not see it."
            assertContains scoped "name=\"article\" value=\"123e4567-e89b-42d3-a456-426614174002\""
            scoped @?= render (GrantView (Set.singleton DeleteArticles) oneArticle Nothing) Nothing
            assertMissing scoped "This link offers no actions"
            let unnamed = render (GrantView (Set.singleton DeleteArticles) whole Nothing) Nothing
            assertMissing unnamed "<form"
            assertContains unnamed "This link offers no actions on this page."
        , testCase "deletion form decoding needs only a well-formed article" $ do
            decodeDeleteForm "article=123e4567-e89b-42d3-a456-426614174002&revision=x&_method=PUT" @?= Just article
            decodeDeleteForm "article=123e4567-e89b-42d3-a456-426614174002&article=123e4567-e89b-42d3-a456-426614174003" @?= Just article
            mapM_ (\body -> decodeDeleteForm body @?= Nothing) ["", "revision=0", "article=", "article=x", "article=%FF"]
        , testCase "a rejected title edit appears in the form of its article, or as a notice without one" $ do
            let editor = GrantView (Set.fromList [ReadArticles, ChangeTitles]) whole Nothing
                rejected problem = plainPage{extrasRejected = Just (RejectedTitle (TitleInput article (Revision 1) "\"><script>") problem)}
                page problem articles = LazyByteString.toStrict (renderBearerPage "token" (rejected problem) editor (Just articles))
                stale = page TitleStale [listed]
                invalid = page TitleInvalid [listed]
                missing = page TitleStale []
            assertContains stale "This article changed after you opened the page"
            assertContains stale "name=\"revision\" value=\"3\""
            assertContains invalid "The title must"
            assertContains invalid "name=\"revision\" value=\"1\""
            mapM_ (\html -> assertContains html "value=\"&quot;&gt;&lt;script&gt;\"" >> assertMissing html "no longer exists") [stale, invalid]
            assertContains missing "The article you edited no longer exists."
            assertMissing missing "script"
        , testCase "a stale read-state edit appears at its article and leaves the title form alone" $ do
            let editor = GrantView (Set.fromList [ReadArticles, ChangeTitles, ChangeReadState]) whole Nothing
                page articles = LazyByteString.toStrict (renderBearerPage "token" plainPage{extrasRejected = Just (StaleState article)} editor (Just articles))
                stale = page [listed]
            assertContains stale "so your last change was not saved. It is now marked as unread."
            assertMissing stale "its title was not replaced"
            assertContains stale "value=\"Listed\""
            assertContains (page []) "The article you edited no longer exists."
        , testCase "read-state form decoding accepts only the two states" $ do
            let decode state = decodeStateForm ("article=123e4567-e89b-42d3-a456-426614174002&revision=7&_method=DELETE&state=" <> state)
            map decode ["read", "unread"] @?= map (Just . StateInput article (Revision 7)) [Read, Unread]
            mapM_ (\state -> decode state @?= Nothing) ["", "Read", "read+", "%FF"]
            decodeStateForm "article=123e4567-e89b-42d3-a456-426614174002&revision=7" @?= Nothing
            decodeStateForm "article=123e4567-e89b-42d3-a456-426614174002&revision=-1&state=read" @?= Nothing
            decodeStateForm "revision=7&state=read" @?= Nothing
        , testCase "title form decoding rejects malformed articles and revisions but keeps any title" $ do
            let decode fields = decodeTitleForm ("article=123e4567-e89b-42d3-a456-426614174002&" <> fields)
                expected number = Just . TitleInput article (Revision number)
            decode "revision=0&title=+A+title+&_method=DELETE" @?= expected 0 " A title "
            decode "revision=7" @?= expected 7 ""
            decode "revision=9223372036854775808&title=x" @?= expected 9223372036854775808 "x"
            mapM_ (\number -> decode ("title=x&revision=" <> number) @?= Nothing) ["", "-1", "%2B1", "1x", "1.0", "10000000000000000000", "%FF"]
            decode "revision=0&title=%FF" @?= Nothing
            decodeTitleForm "article=123E4567-e89b-42d3-a456-426614174002&revision=0&title=x" @?= Nothing
        , testCase "an expiring grant shows its deadline" $
            assertContains
                (render (GrantView (Set.singleton ReadArticles) whole (Just (UTCTime (fromGregorian 2026 10 5) 3600))) (Just []))
                "This link expires on 2026-10-05 at 01:00 UTC."
        ]
  where
    render view = LazyByteString.toStrict . renderBearerPage "token" plainPage view
    whole = WholeCollection collection
    oneArticle = OneArticle collection article
    listed = Revised (newArticle article (valid (mkTitle "Listed")) (valid (parseWebUrl "https://example.com/")) (day 0)) (Revision 3)

-- | Whether the policy permits an operation to a child of the root grant.
permittedBy :: Permissions -> Scope -> Operation -> Bool
permittedBy permissions scope operation = isRight (decide (day 0) chain operation)
  where
    chain = valid (validateChain (day 0) collection (grantId child) [child, root])
    root = GrantSnapshot (valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174004")) Nothing (WholeCollection collection) (Set.fromList [minBound .. maxBound]) Nothing 0
    child = GrantSnapshot (valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174005")) (Just (grantId root)) scope permissions (Just (day 1)) 1

collection :: CollectionId
collection = valid (parseCollectionId "123e4567-e89b-42d3-a456-426614174000")

article, otherArticle :: ArticleId
article = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174002")
otherArticle = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174003")
