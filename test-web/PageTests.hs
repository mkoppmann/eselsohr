{- |
Module      : PageTests
Description : Tests of the pure bearer page

The tests render the page for grant descriptions directly.
For every set of permissions and both scopes, they compare the checks for its forms with the operation policy.
-}
module PageTests (pageTests) where

import Control.Monad (forM_)
import Data.ByteString.Char8 qualified as Char8
import Data.Either (isRight)
import Data.List (subsequences)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Time (UTCTime (..), fromGregorian)
import Eselsohr.Article (ArticleState (..), Change (..), mkTitle, newArticle, parseTags, renderTitle, setReadState)
import Eselsohr.Authorization (Operation (..), decide)
import Eselsohr.Capability (GrantSnapshot (..), Permission (..), Permissions, Scope (..), validateChain)
import Eselsohr.Id (ArticleId, CollectionId, parseArticleId, parseCapabilityId, parseCollectionId)
import Eselsohr.Link (LinkRequest (..), LinkScope (..), mkAdditionLimit, mkLifetime, renderLinkName)
import Eselsohr.Listing (Filter (..), unlimited)
import Eselsohr.Store (Revised (..), Revision (..), summarize)
import Eselsohr.Web.BearerPage (Occasion (..))
import Eselsohr.Web.Form (AddField (..), AddInput (..), AddProblem (..), EditField (..), EditInput (..), EditProblem (..), RejectedEdit (..), StateInput (..), TitleRule (..), decodeAddForm, decodeDeleteForm, decodeEditForm, decodeLinkForm, decodeStateForm, validateAdd, validateEdit)
import Eselsohr.Web.Offer (mayAddArticles, mayChangeReadState, mayChangeTags, mayChangeTitle, mayDeleteArticle, mayInspectLinks, mayIssueLinks, mayRevokeLinks)
import Eselsohr.Web.View (Notice (..))
import Eselsohr.WebUrl (parseWebUrl)
import Numeric.Natural (Natural)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import WebFixtures

pageTests :: TestTree
pageTests =
    testGroup
        "Bearer page sections"
        [ testCase "whole-collection AddArticles shows the add form" $ do
            let html = render (summaryOf (Set.singleton AddArticles) whole Nothing) []
            assertContains html "action=\"/b/token/add\""
            mapM_ (assertMissing html) ["<li", "No articles yet.", "This link offers no actions"]
        , testCase "AddArticles on one article shows no add form" $ do
            let html = render (summaryOf (Set.fromList [AddArticles, ChangeTitles]) oneArticle Nothing) []
            assertMissing html "<form"
            assertContains html "This link offers no actions on this page."
        , testCase "an empty readable collection says so" $ do
            let html = render (summaryOf (Set.singleton ReadArticles) whole Nothing) []
            assertContains html "No articles yet."
            assertMissing html "<form"
            assertMissing html "This link offers no actions"
        , testCase "a grant without permissions shows the neutral text" $
            assertContains (render (summaryOf Set.empty whole Nothing) []) "This link offers no actions on this page."
        , testCase "the submission notice and a failed submission's values and messages" $ do
            let adder = summaryOf (Set.singleton AddArticles) whole Nothing
                input = AddInput "\"><script>" "<b>title</b>"
                notice = renderedPage (TitleRequired, Visited [ArticleSubmitted]) firstPage adder []
                rejected = renderedPage (TitleRequired, AdditionRejected input (InvalidEntries [UrlEntry, TitleEntry])) firstPage adder []
            assertContains notice "Your article was added, unless the collection already contained its URL."
            assertMissing rejected "Your article was added"
            assertContains rejected "The URL must be"
            assertContains rejected "The title must"
            assertContains rejected "value=\"&quot;&gt;&lt;script&gt;\""
            assertContains rejected "value=\"&lt;b&gt;title&lt;/b&gt;\""
            assertMissing rejected "<script"
        , testCase "a URL that the collection already contains has its own message at the add form" $ do
            let html = renderedPage (TitleRequired, AdditionRejected (AddInput "https://example.com/" "Submitted") StoredUrl) firstPage (summaryOf (Set.fromList [ReadArticles, AddArticles]) whole Nothing) [listed]
            mapM_ (assertContains html) ["This collection already contains an article with this URL, so nothing was added. The article keeps its title.", "value=\"https://example.com/\"", "value=\"Submitted\"", ">Listed</a>"]
            mapM_ (assertMissing html) ["Your article was added", "The URL must be", "The title must"]
        , testCase "form decoding ignores other fields and rejects non-UTF-8 text" $ do
            decodeAddForm "url=https%3A%2F%2Fexample.com%2F&title=A+title&_method=DELETE&goto=https%3A%2F%2Fevil.example" @?= Just (AddInput "https://example.com/" "A title")
            decodeAddForm "title=Only" @?= Just (AddInput "" "Only")
            decodeAddForm "url=%FF&title=x" @?= Nothing
        , testCase "only ampersands separate form fields" $ do
            decodeAddForm "url=https://example.com/a;b?c=d&title=One;+two" @?= Just (AddInput "https://example.com/a;b?c=d" "One; two")
            decodeAddForm "url=a%26b&title=c%3Bd" @?= Just (AddInput "a&b" "c;d")
        , testCase "validation reports every failing field and trims the URL" $ do
            let result titles url title = fmap (fmap renderTitle . snd) (validateAdd titles (AddInput url title))
                (noSource, source) = (Nothing, Just "source") :: (Maybe Text, Maybe Text)
                long = Text.replicate 501 "a"
            forM_ [noSource, source] $ \titles -> do
                result titles " https://example.com/ " " A  title" @?= Right (Right "A title")
                result titles "ftp://example.com/" "A title" @?= Left [UrlEntry]
                result titles "https://example.com/" long @?= Left [TitleEntry]
                result titles "" long @?= Left [UrlEntry, TitleEntry]
            forM_ ["", " \n", "\x200b\x3164"] $ \empty -> do
                result noSource "https://example.com/" empty @?= Left [TitleEntry]
                result noSource "" empty @?= Left [UrlEntry, TitleEntry]
                result source "https://example.com/" empty @?= Right (Left "source")
                result source "" empty @?= Left [UrlEntry]
        , testCase "ReadArticles and ChangeTitles show a form with the title of each article" $ do
            let editor = Set.fromList [ReadArticles, ChangeTitles]
                html = render (summaryOf editor whole Nothing) [listed]
            assertContains html "action=\"/b/token/edit#426614174002\""
            assertContains html "name=\"edition\" value=\"123e4567-e89b-42d3-a456-426614174002.3\""
            assertContains html "name=\"title\""
            assertContains html "value=\"Listed\""
            assertMissing (render (summaryOf (Set.singleton ReadArticles) whole Nothing) [listed]) "method=\"post\""
        , testCase "ReadArticles and ChangeReadState show a form with the opposite state of each article" $ do
            let page state = render (summaryOf (Set.fromList [ReadArticles, ChangeReadState]) oneArticle Nothing) [listed{revisedValue = setReadState state (revisedValue listed)}]
                unread = page Unread
                read' = page Read
            forM_ [unread, read'] $ \html -> do
                assertContains html "action=\"/b/token/state\""
                assertMissing html "/b/token/edit"
            assertContains unread "name=\"read\" value=\"123e4567-e89b-42d3-a456-426614174002.3\""
            assertContains unread ">Mark as read</button>"
            assertContains read' "name=\"unread\" value=\"123e4567-e89b-42d3-a456-426614174002.3\""
            assertContains read' ">Mark as unread</button>"
        , testCase "the checks for the forms agree with the operation policy, and only grants that can pass on something useful issue links, for all permissions and scopes" $
            forM_ [(permissions, scope, additions) | permissions <- map Set.fromList (subsequences [minBound .. maxBound]), scope <- [whole, oneArticle], additions <- Nothing : [Just 3 | AddArticles `Set.member` permissions]] $ \choice@(permissions, scope, additions) -> do
                let acting = delegated permissions scope additions
                    grant = summarize acting
                    offered = [mayAddArticles grant, mayInspectLinks grant, mayRevokeLinks grant] <> [may grant target | target <- [article, otherArticle], may <- [mayChangeTitle, mayChangeTags, mayChangeReadState, mayDeleteArticle]]
                    onArticles = [operation collection target | target <- [article, otherArticle], operation <- [RenameArticle, TagArticle, ChangeArticleReadState, DeleteArticle]]
                    permitted = permittedBy acting
                (choice, offered) @?= (choice, map permitted ([AddArticle collection, InspectDescendants, RevokeDescendants] <> onArticles))

                -- Other grants could only issue links that do nothing, and a limited one can’t pass on AddArticles.
                let useful = any permitted (ReadArticlesIn scope : [AddArticle collection | isNothing additions] <> onArticles)
                (choice, mayIssueLinks grant) @?= (choice, permitted (IssueChild (linkBelow acting)) && useful)
        , testCase "ReadArticles and DeleteArticles show a deletion form without a revision for each article" $ do
            let html = render (summaryOf (Set.fromList [ReadArticles, DeleteArticles]) whole Nothing) [listed]
            assertContains html "action=\"/b/token/delete\""
            assertContains html "name=\"article\" value=\"123e4567-e89b-42d3-a456-426614174002\""
            assertContains html ">Delete</button>"
            mapM_ (assertMissing html) ["426614174002.", "/b/token/edit", "/b/token/state"]
            assertMissing (render (summaryOf (Set.fromList [ReadArticles, DeleteArticles]) oneArticle Nothing) [listed]) "but not see it"
        , testCase "a listed article has one deletion form for each scope and state, also beside a rejected edit" $ do
            let deleter = summaryOf (Set.fromList [ReadArticles, ChangeTitles, DeleteArticles])
                rejected = RejectedInput (EditInput article (Revision 1) (NonEmpty.singleton (TitleField, "Submitted"))) StaleInput
            forM_ ((,,) <$> [whole, oneArticle] <*> [Unread, Read] <*> [Visited [], EditRejected rejected]) $ \(scope, state, occasion) -> do
                let shown = listed{revisedValue = setReadState state (revisedValue listed)}
                    html = renderedPage (TitleRequired, occasion) (unlimited Everything 1) (deleter scope (Just (day 1))) [shown]
                Text.count "/b/token/delete" (decodeUtf8 html) @?= 1
        , testCase "DeleteArticles without Read shows a deletion form only for the article of its scope" $ do
            let blind = Set.delete ReadArticles (Set.fromList [minBound .. maxBound])
                scoped = render (summaryOf blind oneArticle Nothing) []
            assertContains scoped "This link lets you delete one article, but not see it."
            assertContains scoped "name=\"article\" value=\"123e4567-e89b-42d3-a456-426614174002\""
            render (summaryOf (Set.difference blind (Set.fromList [Delegate, InspectLinks, RevokeLinks])) oneArticle Nothing) [] @?= render (summaryOf (Set.singleton DeleteArticles) oneArticle Nothing) []
            assertMissing scoped "This link offers no actions"
            let unnamed = render (summaryOf (Set.singleton DeleteArticles) whole Nothing) []
            assertMissing unnamed "<form"
            assertContains unnamed "This link offers no actions on this page."
        , testCase "deletion form decoding needs only a well-formed article" $ do
            decodeDeleteForm "article=123e4567-e89b-42d3-a456-426614174002&edition=x&_method=PUT" @?= Just article
            decodeDeleteForm "article=123e4567-e89b-42d3-a456-426614174002&article=123e4567-e89b-42d3-a456-426614174003" @?= Just article
            mapM_ (\body -> decodeDeleteForm body @?= Nothing) ["", "edition=123e4567-e89b-42d3-a456-426614174002.0", "article=", "article=x", "article=%FF"]
        , testCase "a rejected edit appears in the form of its article, or as a notice without one" $ do
            let editor = summaryOf (Set.fromList [ReadArticles, ChangeTitles, ChangeTags]) whole Nothing
                input = EditInput article (Revision 1) ((TitleField, "\"><script>") :| [(TagsField, "<b>\"")])
                page problem = renderedPage (TitleRequired, EditRejected (RejectedInput input problem)) firstPage editor
                stale = page StaleInput [listed]
                invalid = page (InvalidFields [TitleField]) [listed]
                missing = page StaleInput []
            assertContains stale "This article changed after you opened the page"
            assertContains stale "value=\"123e4567-e89b-42d3-a456-426614174002.3\""
            assertContains invalid "The title must"
            assertContains invalid "value=\"123e4567-e89b-42d3-a456-426614174002.1\""
            forM_ [stale, invalid] $ \html -> do
                mapM_ (assertContains html) ["value=\"&quot;&gt;&lt;script&gt;\"", "value=\"&lt;b&gt;&quot;\""]
                assertMissing html "no longer exists"
            assertContains missing "The article you edited no longer exists."
            assertMissing missing "script"
        , testCase "a stale read-state edit appears in a message and leaves the form for the title alone" $ do
            let editor = summaryOf (Set.fromList [ReadArticles, ChangeTitles, ChangeReadState]) whole Nothing
                page = renderedPage (TitleRequired, EditRejected (StaleState article)) firstPage editor
                stale = page [listed]
            assertContains stale "so your last change was not saved. It is now marked as unread."
            assertMissing stale "your edit was not saved"
            assertContains stale "value=\"Listed\""
            assertContains (page []) "The article you edited no longer exists."
        , testCase "read-state form decoding accepts only the two states" $ do
            let edition = "=123e4567-e89b-42d3-a456-426614174002.7"
            forM_ [("read", Read), ("unread", Unread)] $ \(name, state) -> do
                decodeStateForm ("_method=DELETE&" <> name <> edition) @?= Just (StateInput article (Revision 7) state)
                mapM_ (\value -> decodeStateForm (name <> value) @?= Nothing) malformedEditions
            forM_ ["", "state" <> edition, "Read" <> edition, "read+" <> edition, "read" <> edition <> "&unread" <> edition, "read" <> edition <> "&read" <> edition, "read" <> edition <> "&unread=%FF"] $ \body ->
                (body, decodeStateForm body) @?= (body, Nothing)
        , testCase "link form decoding reads every permission, both scopes, and the days" $ do
            let request days permissions scope = LinkRequest (Set.fromList permissions) scope <$> either (const Nothing) Just (mkLifetime days) <*> pure Nothing <*> pure False <*> pure Nothing
            decodeLinkForm "permission=read&permission=add&permission=title&permission=tags&permission=state&permission=delete&permission=delegate&permission=inspect&permission=revoke&scope=collection&days=36500"
                @?= request 36500 [minBound .. maxBound] LinkToCollection
            forM_ (zip ["read", "add", "title", "tags", "state", "delete", "delegate", "inspect", "revoke"] [minBound .. maxBound]) $ \(name, permission) ->
                decodeLinkForm ("days=1&scope=123e4567-e89b-42d3-a456-426614174002&permission=" <> name) @?= request 1 [permission] (LinkToArticle article)
            decodeLinkForm "scope=collection&days=7&_method=GET&permissions=read" @?= request 7 [] LinkToCollection
            decodeLinkForm "permission=read&permission=read&scope=collection&days=7" @?= request 7 [ReadArticles] LinkToCollection
            decodeLinkForm "permission=read+title&permission=delegate%20inspect+revoke&scope=collection&days=7" @?= request 7 [ReadArticles, ChangeTitles, Delegate, InspectLinks, RevokeLinks] LinkToCollection
            forM_ ["", "+", "+read", "read+", "read++add", "read,add", "read%09add", "read+owner"] $ \permissions ->
                decodeLinkForm ("scope=collection&days=7&permission=" <> permissions) @?= Nothing
            mapM_ (\body -> decodeLinkForm body @?= Nothing) ["", "scope=collection", "days=7", "scope=collection&scope=collection&days=7", "scope=collection&days=7&days=7", "scope=collection&days=0", "scope=&days=7", "scope=collection&days=%2B7", "scope=%FF&days=7", "permission=%FF&scope=collection&days=7", "permission=Read&scope=collection&days=7"]
        , testCase "link form decoding reads a name, which can be missing or blank, but not malformed or repeated" $ do
            let decode fields = fmap renderLinkName . requestedName <$> decodeLinkForm ("scope=collection&days=7" <> fields)
            forM_ [("", Nothing), ("&name=", Nothing), ("&name=+%09+", Nothing), ("&name=%C2%85%E2%80%8B", Nothing), ("&name=+Book++club+", Just "Book club"), ("&name=" <> Char8.replicate 100 'a', Just (Text.replicate 100 "a"))] $ \(fields, name) ->
                decode fields @?= Just name
            mapM_ (\fields -> decode fields @?= Nothing) ["&name=%FF", "&name=a%00", "&name=" <> Char8.replicate 101 'a', "&name=a&name=a", "&name=&name=a"]
        , testCase "link form decoding reads the choice of a one-time link, which can be missing, but not malformed or repeated" $ do
            let decode fields = requestedOneTime <$> decodeLinkForm ("scope=collection&days=7" <> fields)
            mapM_ (\(fields, oneTime) -> decode fields @?= Just oneTime) [("", False), ("&one_time=yes&One-time=yes", False), ("&one-time=yes", True)]
            mapM_ (\fields -> (fields, decode fields) @?= (fields, Nothing)) ["&one-time", "&one-time=", "&one-time=no", "&one-time=Yes", "&one-time=yes+", "&one-time=%FF", "&one-time=yes&one-time=yes", "&one-time=yes&one-time="]
        , testCase "link form decoding reads a limit of additions, which can be missing or empty, but not malformed or repeated" $ do
            let decode fields = requestedAdditions <$> decodeLinkForm ("scope=collection&days=7" <> fields)
                limit = Just . valid . mkAdditionLimit
            mapM_ (\(fields, additions) -> decode fields @?= Just additions) [("", Nothing), ("&additions=", Nothing), ("&Additions=0", Nothing), ("&additions=1", limit 1), ("&additions=1000", limit 1000)]
            mapM_ (\fields -> (fields, decode fields) @?= (fields, Nothing)) ["&additions=0", "&additions=1001", "&additions=-1", "&additions=+1", "&additions=1+", "&additions=%2B1", "&additions=1.0", "&additions=1e2", "&additions=x", "&additions=%FF", "&additions=" <> Char8.replicate 20 '1', "&additions=1&additions=1", "&additions=&additions=1"]
        , testCase "an edit has one article and revision, and a title, tags, or both, which can be any text" $ do
            let edition = "edition=123e4567-e89b-42d3-a456-426614174002"
                decoded number = Just . EditInput article (Revision number)
            decodeEditForm (edition <> ".0&title=+A+title+&_method=DELETE") @?= decoded 0 (NonEmpty.singleton (TitleField, " A title "))
            decodeEditForm (edition <> ".7&tags=") @?= decoded 7 (NonEmpty.singleton (TagsField, ""))
            decodeEditForm (edition <> ".9223372036854775808&tags=+One%2C,two&title=") @?= decoded 9223372036854775808 ((TitleField, "") :| [(TagsField, " One,,two")])
            forM_ ["", "&title=%FF", "&title=x&tags=%FF", "&title=x&title=x", "&tags=&tags=", "&title=x&tags=&tags=a", "&title=x&" <> edition <> ".0"] $ \fields ->
                (fields, decodeEditForm (edition <> ".0" <> fields)) @?= (fields, Nothing)
            mapM_ (\value -> decodeEditForm ("title=x&edition" <> value) @?= Nothing) malformedEditions
            mapM_ (\body -> decodeEditForm body @?= Nothing) ["title=x", "article=123e4567-e89b-42d3-a456-426614174002&title=x"]
        , testCase "an edit is valid if each of its values is, and otherwise names those that are not" $ do
            let validated = validateEdit . EditInput article (Revision 0)
                (title, tags) = (valid (mkTitle "New"), valid (parseTags "a, b"))
            validated (NonEmpty.singleton (TitleField, " New ")) @?= Right (NonEmpty.singleton (NewTitle title))
            validated (NonEmpty.singleton (TagsField, "B,a")) @?= Right (NonEmpty.singleton (NewTags tags))
            validated ((TitleField, "New") :| [(TagsField, "a,b")]) @?= Right (NewTitle title :| [NewTags tags])
            validated ((TitleField, "") :| [(TagsField, "")]) @?= Left [TitleField]
            validated ((TitleField, "New") :| [(TagsField, "\0")]) @?= Left [TagsField]
            validated ((TitleField, "") :| [(TagsField, "\0")]) @?= Left [TitleField, TagsField]
        , testCase "an expiring grant shows its deadline and the time left" $
            assertContains
                (render (summaryOf (Set.singleton ReadArticles) whole (Just (UTCTime (fromGregorian 2026 1 5) 3600))) [])
                "This link expires within 5 days, on 2026-01-05 at 01:00 UTC."
        ]
  where
    -- What follows the name of a field whose value is no edition.
    malformedEditions = ["", "=", "=%FF", "=x.0", "=123E4567-e89b-42d3-a456-426614174002.0", "=123e4567-e89b-42d3-a456-426614174002", "=123e4567-e89b-42d3-a456-426614174002.0.0"] <> map ("=123e4567-e89b-42d3-a456-426614174002." <>) ["", "-1", "%2B1", "1x", "1.0", "10000000000000000000", "%FF"]
    render = renderedPage plainPage firstPage
    firstPage = unlimited OnlyUnread 1
    whole = WholeCollection collection
    oneArticle = OneArticle collection article
    listed = Revised (newArticle article (valid (mkTitle "Listed")) (valid (parseWebUrl "https://example.com/")) (day 0)) (Revision 3)

-- | Whether the policy permits an operation to a child of the root grant.
permittedBy :: GrantSnapshot -> Operation -> Bool
permittedBy child operation = isRight (decide (day 0) chain operation)
  where
    chain = valid (validateChain (day 0) collection (grantId child) [child, root])
    root = GrantSnapshot (valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174004")) Nothing (WholeCollection collection) (Set.fromList [minBound .. maxBound]) Nothing 0 Nothing Nothing

delegated :: Permissions -> Scope -> Maybe Natural -> GrantSnapshot
delegated permissions scope = GrantSnapshot (valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174005")) (Just (valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174004"))) scope permissions (Just (day 1)) 1 Nothing

linkBelow :: GrantSnapshot -> GrantSnapshot
linkBelow parent = GrantSnapshot (valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174006")) (Just (grantId parent)) (grantScope parent) Set.empty (Just (day 1)) 2 Nothing Nothing

collection :: CollectionId
collection = valid (parseCollectionId "123e4567-e89b-42d3-a456-426614174000")

article, otherArticle :: ArticleId
article = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174002")
otherArticle = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174003")
