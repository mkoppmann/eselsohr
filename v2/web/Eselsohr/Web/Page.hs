{- |
Module      : Eselsohr.Web.Page
Description : The page of a presented bearer

'renderBearerPage' renders the one page of a bearer from the description of its grant and, when the grant has ReadArticles, the articles of its scope.
It is a pure function: the page shows only what the grant permits, and every link and form target is built from the presented bearer text.
Its heading names the grant's scope, a collection or an article.

A grant with ReadArticles sees its articles newest first, each title linking to its URL with its read state and the day it was added; titles and URLs are escaped text.
A grant with AddArticles on the whole collection, as 'mayAddArticles' decides, sees the add form, which posts to @/b/\<bearer\>/add@.
A grant that may change the title of a listed article, as 'mayChangeTitle' decides, sees a title form beside it, which posts the article’s identifier, its stored revision, and the new title to @/b/\<bearer\>/title@.
A grant that permits none of this sees a page without articles or forms.

t'PageExtras' adds what a submission led to: the fixed notice that an article was submitted, after the redirect of an addition, or the submitted values with a message for each problem, after a submission that was not applied.
The submitted values appear only as escaped text in the form they came from.
A rejected title edit is shown in the form of its article, or as a notice when the page no longer lists that article.
After a stale edit the form carries the stored revision, so submitting it again replaces the title that the page now shows.
After an invalid title it keeps the submitted revision, so an article that changed in the meantime still conflicts.

An expiring grant also shows its deadline.
-}
module Eselsohr.Web.Page
    ( PageExtras (..)
    , plainPage
    , renderBearerPage
    , mayAddArticles
    , mayChangeTitle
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
import Eselsohr.Web.Form (AddInput (..), FieldProblem (..), RejectedTitle (..), TitleInput (..), TitleProblem (..), emptyAddInput)
import Eselsohr.Web.Html (document)
import Eselsohr.WebUrl (renderWebUrl)
import Lucid

-- | Whether the page shows a submission notice, and the input of a submission that was not applied.
data PageExtras = PageExtras
    { extrasSubmitted :: Bool
    , extrasInput :: AddInput
    , extrasTitle :: Maybe RejectedTitle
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
    maybe mempty (articleList presented (extrasTitle extras) view) articles
    when (not mayAdd && null articles) $
        p_ "This link offers no actions on this page."
  where
    mayAdd = mayAddArticles view
    missing = any (\rejected -> not (any (any (concerns rejected)) articles)) (extrasTitle extras)
    heading = if wholeCollection (viewScope view) then "Collection" else "Article"

-- | Whether the grant may add articles, which needs AddArticles on the whole collection.
mayAddArticles :: GrantView -> Bool
mayAddArticles view = AddArticles `Set.member` viewPermissions view && wholeCollection (viewScope view)

-- | Whether the grant may change the title of the article, which needs ReadArticles and ChangeTitles on it.
mayChangeTitle :: GrantView -> ArticleId -> Bool
mayChangeTitle view article = all (`Set.member` viewPermissions view) [ReadArticles, ChangeTitles] && covered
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
            input_ [type_ "text", name_ "title", required_ "", maxlength_ "4096", value_ (inputTitle input)]
        button_ [type_ "submit"] "Add"

problemText :: FieldProblem -> Html ()
problemText = \case
    InvalidUrl -> "The URL must be a complete http or https address, such as https://example.org/article, without a user name or a port other than the default."
    InvalidTitle -> "The title must contain text, at most 500 characters once spaces are joined, and no control characters."

articleList :: Text -> Maybe RejectedTitle -> GrantView -> [Revised Article] -> Html ()
articleList presented rejected view articles = section_ $ do
    h2_ "Articles"
    case sortOn (Down . articleCreatedAt . revisedValue) articles of
        [] -> p_ "No articles yet."
        sorted -> ul_ (mapM_ item sorted)
  where
    item listed = li_ $ do
        articleSummary (revisedValue listed)
        when (mayChangeTitle view (articleId (revisedValue listed))) $
            titleForm presented (mfilter (`concerns` listed) rejected) listed

articleSummary :: Article -> Html ()
articleSummary article = do
    a_ [href_ (renderWebUrl (articleUrl article)), rel_ "noreferrer noopener"] (toHtml (renderTitle (articleTitle article)))
    " (" <> stateText (articleState article) <> ", added " <> toHtml (day (articleCreatedAt article)) <> ")"
  where
    stateText = \case
        Unread -> "unread"
        Read -> "read"
    day = Text.pack . formatTime defaultTimeLocale "%Y-%m-%d"

concerns :: RejectedTitle -> Revised Article -> Bool
concerns (RejectedTitle input _) listed = titleArticle input == articleId (revisedValue listed)

-- | The title form of a listed article, showing its rejected edit again if there is one.
titleForm :: Text -> Maybe RejectedTitle -> Revised Article -> Html ()
titleForm presented rejected (Revised article stored) = do
    mapM_ (\(RejectedTitle _ problem) -> p_ (titleProblemText problem)) rejected
    form_ [method_ "post", action_ ("/b/" <> presented <> "/title")] $ do
        input_ [type_ "hidden", name_ "article", value_ (renderArticleId (articleId article))]
        input_ [type_ "hidden", name_ "revision", value_ (renderRevision expected)]
        p_ $ do
            label_ $ do
                "Title "
                input_ [type_ "text", name_ "title", required_ "", maxlength_ "4096", value_ title]
            " "
            button_ [type_ "submit"] "Change title"
  where
    (title, expected) = case rejected of
        Nothing -> (renderTitle (articleTitle article), stored)
        Just (RejectedTitle input TitleInvalid) -> (titleText input, titleRevision input)
        Just (RejectedTitle input TitleStale) -> (titleText input, stored)
    renderRevision (Revision number) = Text.pack (show number)

titleProblemText :: TitleProblem -> Html ()
titleProblemText = \case
    TitleInvalid -> problemText InvalidTitle
    TitleStale -> "This article changed after you opened the page, so its title was not replaced. Submit the form again to replace the title shown above."
