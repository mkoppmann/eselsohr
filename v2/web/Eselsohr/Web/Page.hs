{- |
Module      : Eselsohr.Web.Page
Description : The page of a presented bearer

'renderBearerPage' renders the one page of a bearer from the description of its grant and, when the grant has ReadArticles, the articles of its scope.
It is a pure function: the page shows only what the grant permits, and every link and form target is built from the presented bearer text.
Its heading names the grant's scope, a collection or an article.

A grant with ReadArticles sees its articles newest first, each with its title as a heading that links to its URL, its read state, the host of the URL, and the day it was added; titles and URLs are escaped text.
Nobody records the language or the direction of a title, so every element that shows one declares both as unknown.
A title also has a block of its own, because the effect of characters that reverse the direction ends only with a block; one title could otherwise reverse the text after it.

A grant with AddArticles on the whole collection, as 'mayAddArticles' decides, sees the add form, which posts to @/b/\<bearer\>/add@.
A grant that may change the read state of a listed article, as 'mayChangeReadState' decides, sees a button for the opposite state, which posts the identifier, the stored revision, and this state to @/b/\<bearer\>/state@.
A grant that may change the title of a listed article, as 'mayChangeTitle' decides, sees a title form, which posts the article’s identifier, its stored revision, and the new title to @/b/\<bearer\>/title@.
A grant that may delete a listed article, as 'mayDeleteArticle' decides, sees a deletion form, which posts the identifier to @/b/\<bearer\>/delete@.
Its checkbox makes the browser ask for a confirmation, which the server never receives.
Without ReadArticles, a grant limited to one article sees this form on a page without the title or URL, while one for the whole collection can’t name an article and sees no form.
A grant that permits none of this sees a page without articles or forms.

The title and deletion forms of a listed article are folded, and so is the add form on a page that lists articles.
Every control in the list refers to the title of its article, because its own text is the same for each of them.

t'PageExtras' adds what a submission led to: the fixed notice that an article was submitted, after the redirect of an addition, or the submitted values with a message for each problem, after a submission that was not applied.
The title of the page then starts by saying that nothing was saved, and a field refers to the message about it.
The submitted values appear only as escaped text in the form they came from, which is unfolded.
A rejected edit is shown at the form of its article, or as a notice when the page no longer lists that article.
After a stale title edit the form carries the stored revision, so submitting it again replaces the title that the page now shows, and the field doesn’t count as invalid.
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

import Control.Monad (mfilter, when, zipWithM_)
import Data.ByteString.Lazy (LazyByteString)
import Data.List (find, sortOn)
import Data.Maybe (isJust)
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
import Eselsohr.WebUrl (renderWebUrl, urlHost)
import Lucid
import Lucid.Base (makeAttribute)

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
renderBearerPage presented extras view articles = renderBS . document title heading $ do
    when (extrasSubmitted extras) $ p_ [class_ "notice"] "Your article was submitted."
    when missing $ p_ [class_ "error"] "The article you edited no longer exists."
    mapM_ expiration (viewExpiresAt view)
    when mayAdd (addForm presented (extrasInput extras) (not (all null articles)))
    mapM_ (articleList presented (extrasRejected extras) view) articles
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
    unsaved = isJust (extrasRejected extras) || not (null (inputProblems (extrasInput extras)))
    heading = if wholeCollection (viewScope view) then "Collection" else "Article"
    title = if unsaved then "Not saved: " <> heading else heading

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
expiration deadline = p_ [class_ "quiet"] ("This link expires on " <> toHtml (formatTime defaultTimeLocale "%Y-%m-%d at %H:%M UTC" deadline) <> ".")

------------------------------------------------------------------------
-- Adding articles
------------------------------------------------------------------------

-- | The add form with the input of a rejected addition, folded beside articles unless it has a message.
addForm :: Text -> AddInput -> Bool -> Html ()
addForm presented input besideArticles
    | besideArticles = details_ [open_ "" | not (null (inputProblems input))] $ do
        summary_ "Add an article"
        form
    | otherwise = section_ $ do
        h2_ "Add an article"
        form
  where
    form = form_ [method_ "post", action_ ("/b/" <> presented <> "/add")] $ do
        field "url-problem" "URL" [InvalidUrl, StoredUrl] [type_ "url", name_ "url", maxlength_ "8192", value_ (inputUrl input)]
        field "title-problem" "Title" [InvalidTitle] (titleField (inputTitle input))
        button_ [class_ "main"] "Add"
    field identifier label problems attributes =
        let problem = find (`elem` problems) (inputProblems input)
         in textField identifier (problemText <$> problem) [] label (attributes <> [invalidValue | isJust problem])

problemText :: FieldProblem -> Html ()
problemText = \case
    InvalidUrl -> "The URL must be a complete http or https address, such as https://example.org/article, without a user name or a port other than the default."
    InvalidTitle -> "The title must contain text, at most 500 characters once spaces are joined, and no control characters."
    StoredUrl -> "This collection already contains an article with this URL, so nothing was added. The article keeps its title."

------------------------------------------------------------------------
-- Listed articles
------------------------------------------------------------------------

articleList :: Text -> Maybe RejectedEdit -> GrantView -> [Revised Article] -> Html ()
articleList presented rejected view articles = case sortOn (Down . articleCreatedAt . revisedValue) articles of
    [] -> p_ "No articles yet."
    sorted -> ul_ (zipWithM_ item [1 :: Int ..] sorted)
  where
    item number listed = articleItem presented (mfilter (`concerns` listed) rejected) view ("title-" <> Text.pack (show number)) listed

concerns :: RejectedEdit -> Revised Article -> Bool
concerns rejected listed = rejectedArticle rejected == articleId (revisedValue listed)

{- | A listed article with the forms that the grant permits, and its rejected edit if there is one.
Its title gets the given identifier, which is short because many controls refer to it.
-}
articleItem :: Text -> Maybe RejectedEdit -> GrantView -> Text -> Revised Article -> Html ()
articleItem presented rejected view heading listed@(Revised article _) = li_ (id_ (renderArticleId identifier) : [class_ "unread" | articleState article == Unread]) $ do
    h2_ $ a_ [id_ heading, lang_ "", dir_ "auto", href_ (renderWebUrl (articleUrl article)), rel_ "noreferrer noopener"] (toHtml (renderTitle (articleTitle article)))
    p_ [class_ "quiet"] $ do
        toHtml (stateText (articleState article) <> ", " <> urlHost (articleUrl article) <> ", added ")
        time_ (toHtml (formatTime defaultTimeLocale "%Y-%m-%d" (articleCreatedAt article)))

    when (mayChangeReadState view identifier) (stateForm presented rejected heading listed)
    when (mayTitle || mayDelete) . details_ [open_ "" | titleRejected] $ do
        summary_ (describedBy [heading]) (if mayTitle then "Edit" else "Delete")
        when mayTitle (titleForm presented rejected heading listed)
        when mayDelete (deleteForm presented [heading] identifier)
  where
    identifier = articleId article
    mayTitle = mayChangeTitle view identifier
    mayDelete = mayDeleteArticle view identifier
    titleRejected = case rejected of
        Just (RejectedTitle _ _) -> True
        _ -> False

stateText :: ArticleState -> Text
stateText = \case
    Unread -> "Unread"
    Read -> "Read"

-- | The form that offers the opposite read state of a listed article, with a message if a stale edit of it was rejected.
stateForm :: Text -> Maybe RejectedEdit -> Text -> Revised Article -> Html ()
stateForm presented rejected heading (Revised article stored) = do
    case rejected of
        Just (StaleState _) -> p_ [class_ "error"] ("This article changed after you opened the page, so your last change was not saved. It is now marked as " <> toHtml (Text.toLower (stateText (articleState article))) <> ".")
        _ -> mempty
    editForm presented "state" article stored $ do
        input_ [type_ "hidden", name_ "state", value_ opposite]
        button_ (describedBy [heading]) label
  where
    (opposite, label) = case articleState article of
        Unread -> ("read", "Mark as read")
        Read -> ("unread", "Mark as unread")

-- | The title form of a listed article, showing its rejected edit again if there is one.
titleForm :: Text -> Maybe RejectedEdit -> Text -> Revised Article -> Html ()
titleForm presented rejected heading (Revised article stored) = editForm presented "title" article expected $ do
    textField "edit-problem" (titleProblemText <$> problem) [heading] "Title" $
        titleField title <> [invalidValue | problem == Just TitleInvalid]
    button_ (class_ "main" : describedBy [heading]) "Change title"
  where
    (problem, title, expected) = case rejected of
        Just (RejectedTitle input TitleInvalid) -> (Just TitleInvalid, titleText input, titleRevision input)
        Just (RejectedTitle input TitleStale) -> (Just TitleStale, titleText input, stored)
        _ -> (Nothing, renderTitle (articleTitle article), stored)

titleProblemText :: TitleProblem -> Html ()
titleProblemText = \case
    TitleInvalid -> problemText InvalidTitle
    TitleStale -> "This article changed after you opened the page, so its title was not replaced. Submit the form again to replace the title shown above."

------------------------------------------------------------------------
-- Forms of one article
------------------------------------------------------------------------

-- | The section for an article that the holder may delete but not read, without its title or URL.
unseenArticle :: Text -> ArticleId -> Html ()
unseenArticle presented identifier = section_ $ do
    p_ "This link lets you delete one article, but not see it."
    deleteForm presented [] identifier

-- | The deletion form, whose controls refer to the elements with the given identifiers; its checkbox has no name, so the browser only checks it.
deleteForm :: Text -> [Text] -> ArticleId -> Html ()
deleteForm presented context identifier = articleForm presented "delete" identifier $ do
    label_ $ do
        input_ ([type_ "checkbox", required_ ""] <> describedBy context)
        " Delete this article permanently"
    button_ (describedBy context) "Delete"

-- | A form that posts an edit of an article at the expected revision to an action of the bearer.
editForm :: Text -> Text -> Article -> Revision -> Html () -> Html ()
editForm presented verb article (Revision expected) fields =
    articleForm presented verb (articleId article) $ do
        input_ [type_ "hidden", name_ "revision", value_ (Text.pack (show expected))]
        fields

-- | A form that posts the identifier of an article to an action of the bearer.
articleForm :: Text -> Text -> ArticleId -> Html () -> Html ()
articleForm presented verb identifier fields =
    form_ [class_ verb, method_ "post", action_ ("/b/" <> presented <> "/" <> verb)] $ do
        input_ [type_ "hidden", name_ "article", value_ (renderArticleId identifier)]
        fields

------------------------------------------------------------------------
-- Fields
------------------------------------------------------------------------

{- | A required text field after the message about its submitted value, if there is one.
The field refers to this message, which gets the first identifier, and to the elements with the other identifiers.
-}
textField :: Text -> Maybe (Html ()) -> [Text] -> Html () -> [Attribute] -> Html ()
textField problem message context label attributes = do
    mapM_ (p_ [id_ problem, class_ "error"]) message
    label_ $ do
        label
        " "
        input_ (required_ "" : attributes <> describedBy ([problem | isJust message] <> context))

-- | The attributes of a field for a title.
titleField :: Text -> [Attribute]
titleField title = [type_ "text", name_ "title", lang_ "", dir_ "auto", maxlength_ "4096", value_ title]

describedBy :: [Text] -> [Attribute]
describedBy identifiers = [makeAttribute "aria-describedby" (Text.unwords identifiers) | not (null identifiers)]

-- | Marks a field whose value would be rejected again.
invalidValue :: Attribute
invalidValue = makeAttribute "aria-invalid" "true"
