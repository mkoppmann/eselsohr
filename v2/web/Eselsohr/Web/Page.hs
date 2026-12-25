{- |
Module      : Eselsohr.Web.Page
Description : The page of a presented bearer

'renderBearerPage' renders the one page of a bearer from the description of its grant and, when the grant has ReadArticles, the articles of its scope.
It is a pure function: the page shows only what the grant permits, and every link and form target is built from the presented bearer text.
Its heading names the grant's scope, a collection or an article.

A grant with ReadArticles sees its articles newest first, each title linking to its URL with its read state and the day it was added; titles and URLs are escaped text.
A title has a direction and a block of its own, because the effect of characters that reverse the direction ends only with a block; one title could otherwise reverse the text after it.
A grant with AddArticles on the whole collection, as 'mayAddArticles' decides, sees the add form, which posts to @/b/\<bearer\>/add@.
A grant that may change the title of a listed article, as 'mayChangeTitle' decides, sees a title form beside it, which posts the article’s identifier, its stored revision, and the new title to @/b/\<bearer\>/title@.
A grant that may change the read state of a listed article, as 'mayChangeReadState' decides, sees a button beside it for the opposite state, which posts the identifier, the stored revision, and this state to @/b/\<bearer\>/state@.
A grant that may delete a listed article, as 'mayDeleteArticle' decides, sees a button beside it, which posts the identifier to @/b/\<bearer\>/delete@.
Without ReadArticles, a grant limited to one article sees this button on a page without the title or URL, while one for the whole collection can’t name an article and sees no button.
A grant that permits none of this sees a page without articles or forms.

t'PageExtras' adds what a submission led to: the fixed notice that an article was submitted, after the redirect of an addition, or the submitted values with a message for each problem, after a submission that was not applied.
The submitted values appear only as escaped text in the form they came from.
A rejected edit is shown at the form of its article, or as a notice when the page no longer lists that article.
After a stale title edit the form carries the stored revision, so submitting it again replaces the title that the page now shows.
After an invalid title it keeps the submitted revision, so an article that changed in the meantime still conflicts.

An expiring grant also shows its deadline.
-}
module Eselsohr.Web.Page
    ( PageExtras (..)
    , plainPage
    , renderBearerPage
    , mayAddArticles
    , mayChangeTitle
    , mayChangeReadState
    , mayDeleteArticle
    ) where

import Control.Monad (mfilter, when)
import Data.ByteString.Lazy (LazyByteString)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Eselsohr.Article (Article (..), ArticleState (..), renderTitle)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Id (ArticleId, renderArticleId)
import Eselsohr.Store (GrantView (..), Revised (..), Revision (..))
import Eselsohr.Web.Form (AddInput (..), FieldProblem (..), RejectedEdit (..), TitleInput (..), TitleProblem (..), emptyAddInput, rejectedArticle)
import Eselsohr.Web.Html (document)
import Eselsohr.WebUrl (renderWebUrl)
import Lucid

-- | Whether the page shows a submission notice, and the input of a submission that was not applied.
data PageExtras = PageExtras
    { extrasSubmitted :: Bool
    , extrasInput :: AddInput
    , extrasRejected :: Maybe RejectedEdit
    }

-- | The page without a notice or submitted values.
plainPage :: PageExtras
plainPage = PageExtras False emptyAddInput Nothing

renderBearerPage :: Text -> PageExtras -> GrantView -> Maybe [Revised Article] -> LazyByteString
renderBearerPage presented extras view articles = renderBS . document heading $ do
    when (extrasSubmitted extras) $ p_ "Your article was submitted."
    when missing $ p_ "The article you edited no longer exists."
    maybe mempty expiration (viewExpiresAt view)
    when mayAdd (addForm presented (extrasInput extras))
    maybe mempty (articleList presented (extrasRejected extras) view) articles
    mapM_ (unseenArticle presented) unseen
    when (not mayAdd && null articles && null unseen) $
        p_ "This link offers no actions on this page."
  where
    mayAdd = mayAddArticles view
    -- The one article of a grant that may delete but not read it.
    unseen = case (articles, viewScope view) of
        (Nothing, OneArticle _ identifier) | mayDeleteArticle view identifier -> Just identifier
        _ -> Nothing
    missing = any (\rejected -> not (any (any (concerns rejected)) articles)) (extrasRejected extras)
    heading = if wholeCollection (viewScope view) then "Collection" else "Article"

-- | Whether the grant may add articles, which needs AddArticles on the whole collection.
mayAddArticles :: GrantView -> Bool
mayAddArticles view = AddArticles `Set.member` viewPermissions view && wholeCollection (viewScope view)

-- | Whether the grant may change the title of the article, which needs ReadArticles and ChangeTitles on it.
mayChangeTitle :: GrantView -> ArticleId -> Bool
mayChangeTitle = mayEdit ChangeTitles

-- | Whether the grant may change the read state of the article, which needs ReadArticles and ChangeReadState on it.
mayChangeReadState :: GrantView -> ArticleId -> Bool
mayChangeReadState = mayEdit ChangeReadState

-- | Whether the grant may delete the article, which needs DeleteArticles on it, but not ReadArticles.
mayDeleteArticle :: GrantView -> ArticleId -> Bool
mayDeleteArticle = permitsOn [DeleteArticles]

mayEdit :: Permission -> GrantView -> ArticleId -> Bool
mayEdit permission = permitsOn [ReadArticles, permission]

-- | Whether the grant has all the permissions on the article.
permitsOn :: [Permission] -> GrantView -> ArticleId -> Bool
permitsOn permissions view article = all (`Set.member` viewPermissions view) permissions && covered
  where
    covered = case viewScope view of
        WholeCollection _ -> True
        OneArticle _ identifier -> identifier == article

wholeCollection :: Scope -> Bool
wholeCollection = \case
    WholeCollection _ -> True
    OneArticle _ _ -> False

expiration :: UTCTime -> Html ()
expiration deadline = p_ ("This link expires on " <> toHtml (formatTime defaultTimeLocale "%Y-%m-%d at %H:%M UTC" deadline) <> ".")

addForm :: Text -> AddInput -> Html ()
addForm presented input = section_ $ do
    h2_ "Add an article"
    mapM_ (p_ . problemText) (inputProblems input)
    form_ [method_ "post", action_ ("/b/" <> presented <> "/add")] $ do
        p_ $ label_ $ do
            "URL "
            input_ [type_ "url", name_ "url", required_ "", maxlength_ "8192", value_ (inputUrl input)]
        p_ $ label_ $ do
            "Title "
            input_ [type_ "text", name_ "title", dir_ "auto", required_ "", maxlength_ "4096", value_ (inputTitle input)]
        button_ [type_ "submit"] "Add"

problemText :: FieldProblem -> Html ()
problemText = \case
    InvalidUrl -> "The URL must be a complete http or https address, such as https://example.org/article, without a user name or a port other than the default."
    InvalidTitle -> "The title must contain text, at most 500 characters once spaces are joined, and no control characters."
    StoredUrl -> "This collection already contains an article with this URL, so nothing was added. The article keeps its title."

articleList :: Text -> Maybe RejectedEdit -> GrantView -> [Revised Article] -> Html ()
articleList presented rejected view articles = section_ $ do
    h2_ "Articles"
    case sortOn (Down . articleCreatedAt . revisedValue) articles of
        [] -> p_ "No articles yet."
        sorted -> ul_ (mapM_ item sorted)
  where
    item listed = li_ $ do
        let identifier = articleId (revisedValue listed)
            rejectedHere = mfilter (`concerns` listed) rejected
        articleSummary (revisedValue listed)
        when (mayChangeReadState view identifier) (stateForm presented rejectedHere listed)
        when (mayChangeTitle view identifier) (titleForm presented rejectedHere listed)
        when (mayDeleteArticle view identifier) (deleteForm presented identifier)

articleSummary :: Article -> Html ()
articleSummary article = do
    div_ $ a_ [href_ (renderWebUrl (articleUrl article)), rel_ "noreferrer noopener", dir_ "auto"] (toHtml (renderTitle (articleTitle article)))
    "(" <> stateText (articleState article) <> ", added " <> toHtml (day (articleCreatedAt article)) <> ")"
  where
    day = Text.pack . formatTime defaultTimeLocale "%Y-%m-%d"

stateText :: ArticleState -> Html ()
stateText = \case
    Unread -> "unread"
    Read -> "read"

concerns :: RejectedEdit -> Revised Article -> Bool
concerns rejected listed = rejectedArticle rejected == articleId (revisedValue listed)

-- | The form that offers the opposite read state of a listed article, with a message if a stale edit of it was rejected.
stateForm :: Text -> Maybe RejectedEdit -> Revised Article -> Html ()
stateForm presented rejected (Revised article stored) = do
    case rejected of
        Just (StaleState _) -> p_ ("This article changed after you opened the page, so your last change was not saved. It is now marked as " <> stateText (articleState article) <> ".")
        _ -> mempty
    editForm presented "state" article stored $ do
        input_ [type_ "hidden", name_ "state", value_ opposite]
        p_ (button_ [type_ "submit"] label)
  where
    (opposite, label) = case articleState article of
        Unread -> ("read", "Mark as read")
        Read -> ("unread", "Mark as unread")

-- | The title form of a listed article, showing its rejected edit again if there is one.
titleForm :: Text -> Maybe RejectedEdit -> Revised Article -> Html ()
titleForm presented rejected (Revised article stored) = do
    mapM_ (p_ . titleProblemText) problem
    editForm presented "title" article expected . p_ $ do
        label_ $ do
            "Title "
            input_ [type_ "text", name_ "title", dir_ "auto", required_ "", maxlength_ "4096", value_ title]
        " "
        button_ [type_ "submit"] "Change title"
  where
    (problem, title, expected) = case rejected of
        Just (RejectedTitle input TitleInvalid) -> (Just TitleInvalid, titleText input, titleRevision input)
        Just (RejectedTitle input TitleStale) -> (Just TitleStale, titleText input, stored)
        _ -> (Nothing, renderTitle (articleTitle article), stored)

-- | A form that posts an edit of an article at the expected revision to an action of the bearer.
editForm :: Text -> Text -> Article -> Revision -> Html () -> Html ()
editForm presented verb article (Revision expected) fields =
    articleForm presented verb (articleId article) $ do
        input_ [type_ "hidden", name_ "revision", value_ (Text.pack (show expected))]
        fields

-- | A form that posts the identifier of an article to an action of the bearer.
articleForm :: Text -> Text -> ArticleId -> Html () -> Html ()
articleForm presented verb identifier fields =
    form_ [method_ "post", action_ ("/b/" <> presented <> "/" <> verb)] $ do
        input_ [type_ "hidden", name_ "article", value_ (renderArticleId identifier)]
        fields

deleteForm :: Text -> ArticleId -> Html ()
deleteForm presented identifier = articleForm presented "delete" identifier (p_ (button_ [type_ "submit"] "Delete"))

-- | The section for an article that the holder may delete but not read, without its title or URL.
unseenArticle :: Text -> ArticleId -> Html ()
unseenArticle presented identifier = section_ $ do
    p_ "This link lets you delete one article, but not see it."
    deleteForm presented identifier

titleProblemText :: TitleProblem -> Html ()
titleProblemText = \case
    TitleInvalid -> problemText InvalidTitle
    TitleStale -> "This article changed after you opened the page, so its title was not replaced. Submit the form again to replace the title shown above."
