{- |
Module      : Eselsohr.Web.AddForm
Description : The form that adds an article

The action of the form contains the view as its query, so that a rejected submission shows the same list again.
It has no fragment, since a new article is the first of the list.
-}
module Eselsohr.Web.AddForm
    ( addForm
    , usedUpLink
    ) where

import Control.Monad (forM_, unless, when)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (Article)
import Eselsohr.Listing (Listing (..))
import Eselsohr.Store (Revised (..))
import Eselsohr.Web.ArticleItems (articleLink)
import Eselsohr.Web.Form (AddField (..), AddInput (..), AddProblem (..), TitleRule (..))
import Eselsohr.Web.Html (invalidTitleText, textField, titleField, unknownLanguage)
import Eselsohr.Web.Route (Action (..), actionPath)
import Eselsohr.Web.View (renderView)
import Eselsohr.Web.Wording (additionsLeft)
import Lucid
import Numeric.Natural (Natural)

-- | The add form, folded unless it is filled, maybe with a message, or the holder sees no articles in the collection.
addForm :: Text -> TitleRule -> Maybe Natural -> Maybe (AddInput, Maybe AddProblem) -> Maybe (Listing (Revised Article)) -> Html ()
addForm bearer titleRule remaining filled listing
    | maybe 0 listingTotal listing == 0 = section_ $ do
        h2_ "Add an article"
        form
    | otherwise = details_ [open_ "" | isJust filled] $ do
        summary_ "Add an article"
        form
  where
    form = form_ [method_ "post", action_ (actionPath bearer AddArticle <> foldMap (renderView . listingView) listing)] $ do
        when (problem == Just FullCollection) $ p_ [class_ "error"] "This collection is full, so nothing was added. It accepts articles again once enough others have been deleted."
        mapM_ (p_ [id_ "additions-left"] . toHtml . additionsLeft) remaining
        textField "url-problem" urlProblem ["additions-left" | isJust remaining] "URL" [type_ "url", name_ "url", required_ "", maxlength_ "8192", value_ (foldMap inputUrl input)]
        case titleRule of
            TitleRequired -> titled [] "Title" [required_ ""]
            TitleOptional -> do
                titled ["title-hint"] "Title (optional)" []
                p_ [id_ "title-hint", class_ "quiet"] "Leave this empty to use the title of the web page, which can take a few seconds to find. If there is none, the title is the URL."
        button_ [class_ "main"] "Add"
    (input, problem) = (fst <$> filled, filled >>= snd)
    invalid field = case problem of
        Just (InvalidEntries fields) -> field `elem` fields
        _ -> False
    urlProblem
        | invalid UrlEntry = Just "The URL must be a complete http or https address, such as https://example.org/article, without a user name or a port other than the default."
        | problem == Just StoredUrl = Just $ do
            "This collection already contains an article with this URL, so nothing was added. The article keeps its title."
            forM_ (listing >>= listingFound) $ \(place, Revised article _) -> articleLink bearer place article
        | otherwise = Nothing
    titled context label attributes = textField "title-problem" titleProblem context label (attributes <> titleField (foldMap inputTitle input))
    titleProblem
        | invalid TitleEntry = Just (if titleRule == TitleOptional then "The title can have at most 500 characters once spaces are joined, and no control characters." else invalidTitleText)
        | otherwise = Nothing

{- | What stands in place of the add form once no addition is left, with a rejected submission, so that the holder doesn’t lose it.
Its texts stand in fields, because they could otherwise pass for text of the page, and someone else can have written them.
-}
usedUpLink :: Maybe AddInput -> Html ()
usedUpLink = \case
    Nothing -> p_ (toHtml (additionsLeft 0))
    Just (AddInput url title) -> do
        p_ [class_ "error"] "This link can’t add any more articles, so nothing was added now. If you clicked twice, the first click may have added your article. Someone else who has this link may also have used it up. Ask the person who sent you the link whether your article was added."
        submitted "The URL you submitted" url
        submitted "The title you submitted" title
  where
    submitted :: Html () -> Text -> Html ()
    submitted label text = unless (Text.null (Text.strip text)) $ label_ (label >> " " >> input_ ([readonly_ ""] <> unknownLanguage <> [value_ text]))
