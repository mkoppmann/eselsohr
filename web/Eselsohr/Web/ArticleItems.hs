{- |
Module      : Eselsohr.Web.ArticleItems
Description : Articles on a page, each with the forms that the grant permits

Titles, URLs, tags, and submitted values are escaped text.
The effect of characters that reverse the direction ends only with a block, so each title has one of its own.

Every control refers to the title of its article, because its own text is the same for each of them.

After a stale edit, the form carries the stored revision, so submitting it again replaces what the page now shows.
After an invalid title or invalid tags, it keeps the submitted revision, so an article that changed in the meantime still conflicts.
-}
module Eselsohr.Web.ArticleItems
    ( Forms (..)
    , formsOn
    , articleItems
    , unseenArticle
    , articleLink
    , stateText
    ) where

import Control.Monad (unless, when, zipWithM_)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (defaultTimeLocale, formatTime)
import Eselsohr.Article (Article (..), ArticleState (..), Tag, renderTag, renderTags, renderTitle, tagList)
import Eselsohr.Id (ArticleId, renderArticleId)
import Eselsohr.Link (LinkScope (..))
import Eselsohr.Listing (View)
import Eselsohr.Store (GrantSummary, Revised (..))
import Eselsohr.Web.Address (articleAddress, articleAnchor)
import Eselsohr.Web.Form (EditField (..), EditInput (..), EditProblem (..), RejectedEdit (..), renderEdition, submittedText)
import Eselsohr.Web.Html (describedBy, invalidTitleText, isolated, textField, titleField, unknownLanguage)
import Eselsohr.Web.Offer (coversCollection, mayChangeReadState, mayChangeTags, mayChangeTitle, mayDeleteArticle, mayShare)
import Eselsohr.Web.Route (Action (..), actionPath)
import Eselsohr.WebUrl (renderWebUrl, urlHost)
import Lucid

articleLink :: Text -> View -> Article -> Html ()
articleLink bearer view article = p_ $ a_ (unknownLanguage <> [href_ (articleAddress bearer view (articleId article))]) (toHtml (renderTitle (articleTitle article)))

-- | Whether the element of an article is the target of its fragment, and the action of each of its forms.
data Forms = Forms
    { isTarget :: Bool
    , editAction :: Text
    , stateAction :: Text
    , deleteAction :: Text
    }

-- | The forms on a page without a list, whose actions have neither a view nor a fragment.
formsOn :: Text -> Forms
formsOn bearer = Forms False (actionPath bearer EditArticle) (actionPath bearer ChangeReadState) (actionPath bearer DeleteArticle)

articleItems :: Maybe RejectedEdit -> GrantSummary -> [(Forms, Revised Article)] -> Html ()
articleItems rejected grant = \case
    [] -> p_ "No articles yet."
    articles -> ul_ (zipWithM_ item [1 :: Int ..] articles)
  where
    item number (forms, listed) = articleItem forms (rejectedInput listed) grant ("t" <> Text.show number) listed
    rejectedInput listed = case rejected of
        Just (RejectedInput input problem) | editedArticle input == articleId (revisedValue listed) -> Just (input, problem)
        _ -> Nothing

-- | Each tag is in an element with its comma, so that the stylesheet can keep both on one line.
tagLine :: [Tag] -> Html ()
tagLine = \case
    [] -> mempty
    [tag] -> isolated (renderTag tag)
    tag : others -> span_ (isolated (renderTag tag) <> ",") <> " " <> tagLine others

-- | A listed article, whose title gets the given identifier, which is short because many controls refer to it.
articleItem :: Forms -> Maybe (EditInput, EditProblem) -> GrantSummary -> Text -> Revised Article -> Html ()
articleItem forms rejected grant heading listed@(Revised article _) = li_ ([id_ (articleAnchor identifier) | isTarget forms] <> [class_ "unread" | articleState article == Unread]) $ do
    h2_ $ a_ (id_ heading : unknownLanguage <> [href_ (renderWebUrl (articleUrl article)), rel_ "noreferrer"]) (toHtml (renderTitle (articleTitle article)))
    p_ [class_ "quiet"] $ do
        toHtml (stateText (articleState article) <> ", " <> urlHost (articleUrl article) <> ", added ")
        time_ (toHtml (formatTime defaultTimeLocale "%Y-%m-%d" (articleCreatedAt article)))
    unless (null tags) . p_ [class_ "quiet tags"] $
        "Tags: " <> tagLine tags

    when (mayChangeReadState grant identifier) (stateForm (stateAction forms) heading listed)
    when (coversCollection grant && mayShare grant (LinkToArticle identifier)) $
        submitButton "article" (renderArticleId identifier) [heading] [form_ "share"] "Share"
    when (mayEdit || mayDelete) . details_ [open_ "" | isJust rejected] $ do
        summary_ (describedBy [heading]) (if mayEdit then "Edit" else "Delete")
        when mayEdit (editForm (editAction forms) rejected grant heading listed)
        when mayDelete (deleteForm (deleteAction forms) [heading] identifier)
  where
    identifier = articleId article
    tags = tagList (articleTags article)
    mayEdit = mayChangeTitle grant identifier || mayChangeTags grant identifier
    mayDelete = mayDeleteArticle grant identifier

stateText :: ArticleState -> Text
stateText = \case
    Unread -> "Unread"
    Read -> "Read"

stateForm :: Text -> Text -> Revised Article -> Html ()
stateForm action heading (Revised article stored) =
    articleForm "state" action (submitButton opposite (renderEdition (articleId article) stored) [heading] [] label)
  where
    (opposite, label) = case articleState article of
        Unread -> ("read", "Mark as read")
        Read -> ("unread", "Mark as unread")

editForm :: Text -> Maybe (EditInput, EditProblem) -> GrantSummary -> Text -> Revised Article -> Html ()
editForm action rejected grant heading (Revised article stored) = articleForm "edit" action $ do
    when stale $
        div_ [id_ "stale-edit", class_ "error"] "This article changed after you opened the page, so your edit was not saved. Submit the form again to replace what is shown above with the values below."
    when (mayChangeTitle grant identifier) $
        field TitleField "edit-title-problem" invalidTitleText "Title" (required_ "" : titleField (text TitleField (renderTitle (articleTitle article))))
    when (mayChangeTags grant identifier) $
        field TagsField "edit-tags-problem" "Separate the tags by commas: at most ten, each with at most 50 characters and no control characters." "Tags, separated by commas" (tagsField (text TagsField (renderTags (articleTags article))))
    submitButton "edition" (renderEdition identifier expected) [heading] [class_ "main"] "Save"
  where
    identifier = articleId article
    (stale, expected, invalid) = case rejected of
        Nothing -> (False, stored, [])
        Just (_, StaleInput) -> (True, stored, [])
        Just (input, InvalidFields fields) -> (False, editedRevision input, fields)
    text name current = fromMaybe current (rejected >>= submittedText name . fst)
    field name problem message = textField problem (if name `elem` invalid then Just message else Nothing) (["stale-edit" | stale] <> [heading])

unseenArticle :: Text -> ArticleId -> Html ()
unseenArticle bearer identifier = section_ $ do
    p_ "This link lets you delete one article, but not see it."
    deleteForm (deleteAction (formsOn bearer)) [] identifier

-- | The checkbox has no name, so only the browser asks for this confirmation.
deleteForm :: Text -> [Text] -> ArticleId -> Html ()
deleteForm action context identifier = articleForm "delete" action $ do
    label_ $ do
        input_ ([type_ "checkbox", required_ ""] <> describedBy context)
        " Delete this article permanently"
    submitButton "article" (renderArticleId identifier) context [] "Delete"

-- | A form of this kind that posts to this address, and whose 'submitButton' names the article.
articleForm :: Text -> Text -> Html () -> Html ()
articleForm kind action = form_ [class_ kind, method_ "post", action_ action]

-- | A button that sends a field with this name and value, and refers to the elements with these identifiers.
submitButton :: Text -> Text -> [Text] -> [Attribute] -> Html () -> Html ()
submitButton name value context attributes = button_ (attributes <> [name_ name, value_ value] <> describedBy context)

-- | Without @maxlength@, because every article would repeat it for a text that hardly anyone pastes.
tagsField :: Text -> [Attribute]
tagsField tags = [name_ "tags"] <> unknownLanguage <> [value_ tags]
