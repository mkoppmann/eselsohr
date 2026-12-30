{- |
Module      : Eselsohr.Web.BearerPage
Description : The page of a presented bearer

'renderBearerPage' shows only what the grant permits, as "Eselsohr.Web.Offer" decides.
With DeleteArticles but without ReadArticles, a grant limited to one article sees only a form to delete it, while one for the whole collection sees none, because its page can’t name an article.
-}
module Eselsohr.Web.BearerPage
    ( Readable (..)
    , Occasion (..)
    , renderBearerPage
    ) where

import Control.Monad (forM_, unless, when)
import Data.ByteString.Lazy (LazyByteString)
import Data.Foldable (toList)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (Article (..))
import Eselsohr.Capability (Scope (..))
import Eselsohr.Listing (Listing (..), View (..), noLimits)
import Eselsohr.Store (DescribedGrant (..), GrantSummary (..), Revised (..))
import Eselsohr.Web.AddForm (addForm, usedUpLink)
import Eselsohr.Web.Address (feedAddress, linksAddress, sharingAddress)
import Eselsohr.Web.ArticleItems (articleItems, articleLink, formsOn, stateText, unseenArticle)
import Eselsohr.Web.ArticleLists (articleLists, listTitle)
import Eselsohr.Web.Form (AddInput (..), AddProblem, LinkProblem (..), RejectedEdit (..), TitleRule, rejectedArticle)
import Eselsohr.Web.Html (documentWithFeed, hiddenView)
import Eselsohr.Web.Offer (coversCollection, hasFeed, isUsedUp, mayAddArticles, mayDeleteArticle, mayDeleteCollection, mayExportArticles, mayImportBookmarks, mayInspectLinks, mayReadArticles, mayShare, mayShareFeed)
import Eselsohr.Web.Route (Action (..), actionPath, exportPath)
import Eselsohr.Web.View (Notice (..))
import Eselsohr.Web.Wording (expiration)
import Lucid

data Readable
    = -- | The grant has no ReadArticles.
      NothingReadable
    | ReadableCollection (Listing (Revised Article))
    | ReadableArticle (Maybe (Revised Article))

-- | What led to the page of the bearer: a visit with the notices and the new article of its address, or a submission that changed nothing.
data Occasion
    = Visited [Notice] (Maybe AddInput)
    | AdditionRejected AddInput AddProblem
    | EditRejected RejectedEdit
    | NoLinkCreated LinkProblem

renderBearerPage :: Text -> TitleRule -> Occasion -> DescribedGrant -> Readable -> LazyByteString
renderBearerPage bearer titleRule occasion (DescribedGrant instant grant) readable = renderBS . documentWithFeed feed title heading $ do
    case occasion of
        Visited notices _ -> mapM_ (p_ [class_ "notice"] . noticeText (mayReadArticles grant)) notices
        -- The form shows the problem.
        AdditionRejected _ _ -> mempty
        -- The listing for a rejected edit is the page of its article, unless this no longer exists.
        EditRejected edit -> case (find (concerns edit) articles, edit) of
            (Nothing, _) -> p_ [class_ "error"] "The article you edited no longer exists."
            (Just (Revised article _), StaleState _) -> staleState bearer (listingView <$> listing) article
            (Just _, RejectedInput _ _) -> mempty
        NoLinkCreated problem -> p_ [class_ "error"] (linkProblemText problem)
    mapM_ (\deadline -> p_ [class_ "quiet"] ("This link " <> toHtml (expiration instant deadline) <> ".")) (summaryExpiresAt grant)
    when mayAdd $
        if isUsedUp grant
            then usedUpLink submitted
            else addForm bearer titleRule (summaryAdditionsLeft grant) addition listing
    unless (null actions) (div_ [class_ "actions"] (sequence_ actions))
    case readable of
        ReadableCollection list -> do
            articleLists bearer rejected grant list
            forM_ feed $ \address -> do
                div_ [class_ "actions"] . a_ [href_ address] $ if viewLimits (listingView list) == noLimits then "Feed of new articles" else "Feed of new articles that match your search"
                p_ [class_ "quiet"] "Copy the address of this feed into a feed reader to learn about new articles. Whoever runs the feed reader can then read this collection too."
            when (mayShareFeed grant) $ do
                div_ [class_ "actions"] (a_ [href_ (sharingAddress bearer (listingView list) Nothing <> "#feed")] "Create a feed link")
                p_ [class_ "quiet"] "It lets others see new articles in their feed readers, and allows nothing but reading."
            when (mayDeleteCollection grant) (div_ [class_ "actions"] (a_ [href_ (actionPath bearer DeleteCollection)] "Delete this collection"))
        ReadableArticle _ -> articleItems rejected grant (map (formsOn bearer,) articles)
        NothingReadable -> case summaryScope grant of
            OneArticle identifier | mayDeleteArticle grant identifier -> unseenArticle bearer identifier
            _ -> unless mayAdd (p_ "This link offers no actions on this page.")
  where
    -- They stand above the list, because its end can be far away.
    actions =
        [shareButton bearer grant (listingView <$> listing) | sharesPage]
            -- A grant without the button needs no list, because it can create no links, or only for articles that this page doesn’t show.
            <> [a_ [href_ (linksAddress bearer Nothing 1)] "Created links" | sharesPage && mayInspectLinks grant]
            <> [a_ [href_ (actionPath bearer ImportBookmarks)] "Import bookmarks" | mayImportBookmarks grant]
            <> [a_ [href_ (exportPath bearer)] "Export bookmarks" | mayExportArticles grant && any ((> 0) . listingTotal) listing]
    sharesPage = mayShare grant (summaryScope grant)
    mayAdd = mayAddArticles grant
    listing = case readable of
        ReadableCollection list -> Just list
        _ -> Nothing
    articles = case readable of
        NothingReadable -> []
        ReadableCollection list -> listingArticles list
        ReadableArticle article -> toList article
    addition = case occasion of
        Visited _ proposed -> (,Nothing) <$> proposed
        AdditionRejected input problem -> Just (input, Just problem)
        _ -> Nothing
    submitted = case occasion of
        AdditionRejected input _ -> Just input
        _ -> Nothing
    rejected = case occasion of
        EditRejected edit -> Just edit
        _ -> Nothing
    unsaved = case occasion of
        Visited _ _ -> False
        _ -> True
    feed = if hasFeed grant then feedAddress bearer . viewLimits . listingView <$> listing else Nothing
    heading = if coversCollection grant then "Collection" else "Article"
    title = (if unsaved then "Not saved: " else "") <> maybe heading listTitle listing

-- A bookmark can contain the address with a notice, so it is also true later.
noticeText :: Bool -> Notice -> Html ()
noticeText canRead = \case
    ArticleSubmitted -> if canRead then "Your article was added." else "Your article was added, unless the collection already contained its URL. This link doesn’t show the articles."
    LinkOpened -> "Keep the address of this page, for example as a bookmark. It works for everyone who has it, but the one-time link no longer does."

linkProblemText :: LinkProblem -> Html ()
linkProblemText = \case
    LinkArticleGone -> "The article for the new link no longer exists, so no link was created."
    NoPlaceForLink -> "This collection has no place for another link, so none was created. It accepts links again once enough others have been revoked. Expired links count too."

staleState :: Text -> Maybe View -> Article -> Html ()
staleState bearer view article = div_ [class_ "error"] $ do
    "The article below changed after you opened the page, so your last change was not saved. It is now marked as " <> toHtml (Text.toLower (stateText (articleState article))) <> "."
    mapM_ (\list -> articleLink bearer list article) view

concerns :: RejectedEdit -> Revised Article -> Bool
concerns rejected listed = rejectedArticle rejected == articleId (revisedValue listed)

-- | The form for all buttons that open the page with the forms for links, because a link at each article would repeat the bearer.
shareButton :: Text -> GrantSummary -> Maybe View -> Html ()
shareButton bearer grant view = form_ [id_ "share", method_ "get", action_ (actionPath bearer IssueLink)] $ do
    mapM_ hiddenView view
    button_ (if coversCollection grant then "Share this collection" else "Share this article")
