{- |
Module      : Eselsohr.Web.ArticleLists
Description : The lists of a collection, with their search

The action of each form that posts contains the view as its query, so that the response shows the same list and page number again.
Its fragment names the article at which the holder continues, because browsers keep it when a redirect has none.
This is the article of the form or, if the submission removes it from the list, its neighbor as 'withNeighbors' defines it.
-}
module Eselsohr.Web.ArticleLists
    ( articleLists
    , listTitle
    , describeLimits
    ) where

import Control.Monad (forM_, unless, when)
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (Article (..), Tag, renderTag)
import Eselsohr.Listing (Filter (..), Limits (..), Listing (..), Sizes (..), View (..), listingPages, noLimits, renderSearchText, withNeighbors)
import Eselsohr.Store (GrantSummary, Revised (..))
import Eselsohr.Web.Address (articlePlace, listAddress)
import Eselsohr.Web.ArticleItems (Forms (..), articleItems)
import Eselsohr.Web.Form (RejectedEdit (..))
import Eselsohr.Web.Html (ariaLabel, hiddenView, isolated, pageLinks, pageTitle, unknownLanguage)
import Eselsohr.Web.Route (Action (..), actionPath, bearerPath)
import Eselsohr.Web.View (renderView)
import Lucid
import Lucid.Base (makeAttribute)

articleLists :: Text -> Maybe RejectedEdit -> GrantSummary -> Listing (Revised Article) -> Html ()
articleLists bearer rejected grant listing = do
    when (listingTotal listing > 0 || limits /= noLimits) (searchForm bearer view (listingTags listing))
    nav_ [ariaLabel "Lists"] $ do
        listLink OnlyUnread "Unread" (sizeUnread sizes)
        listLink Everything "All" (sizeAll sizes)
    if null (listingArticles listing) && listingTotal listing > 0
        then p_ ((if sizeAll sizes > 0 then "No unread articles" else "No articles") <> (if limits == noLimits then "." else " match your search."))
        else articleItems rejected grant [(forms listed neighbor, listed) | (listed, neighbor) <- withNeighbors listing]
    pageLinks "Newer" "Older" (\number -> listAddress bearer view{viewPage = number}) page (listingPages listing)
  where
    view@(View chosen limits page) = listingView listing
    sizes = listingSizes listing
    -- After a rejected read state, the browser would skip the message at the top of the page if it found the target of the fragment.
    isTarget = case rejected of
        Just (StaleState _) -> False
        _ -> True
    forms article neighbor =
        Forms
            { isTarget
            , editAction = actionPath bearer EditArticle <> same
            , stateAction = actionPath bearer ChangeReadState <> (if chosen == OnlyUnread then next else same)
            , deleteAction = actionPath bearer DeleteArticle <> next
            }
      where
        same = placeOf article
        next = maybe (renderView view) placeOf neighbor
    placeOf = articlePlace view . articleId . revisedValue
    listLink list name size =
        a_ (href_ (listAddress bearer view{viewFilter = list, viewPage = 1}) : [makeAttribute "aria-current" "true" | list == chosen]) (name <> " (" <> toHtml (Text.show size) <> ")")

{- | The form that limits both lists, and the limits that are in effect.
When the holder goes back to a page, a browser would show the last input again beside a list with other limits, unless the form has @autocomplete="off"@.
The page also states the limits as text, for browsers that ignore this and for holders who changed a field without sending it.
The form offers the current tag even if it isn’t among the given ones, because it would otherwise choose another limit.
-}
searchForm :: Text -> View -> Set Tag -> Html ()
searchForm bearer view@(View _ limits@(Limits tag text) _) tags = do
    form_ [class_ "search", role_ "search", method_ "get", action_ (bearerPath bearer), autocomplete_ "off"] $ do
        hiddenView unsearched
        label_ $ do
            "Search titles and URLs "
            input_ ([type_ "search", name_ "search", maxlength_ "100"] <> unknownLanguage <> [value_ (foldMap renderSearchText text)])
        unless (null offered) . label_ $ do
            "Tag "
            select_ [name_ "tag", lang_ ""] $ do
                option_ [value_ "", lang_ "en"] "Any"
                forM_ (Set.toAscList offered) $ \choice ->
                    option_ [selected_ "" | Just choice == tag] (toHtml (renderTag choice))
        button_ "Search"
    unless (limits == noLimits) . div_ [class_ "notice"] $ do
        "Only articles "
        forM_ tag $ \name -> "with the tag " <> isolated (renderTag name) <> " "
        when (isJust tag && isJust text) "and "
        forM_ text $ \searched -> "with " <> isolated ("“" <> renderSearchText searched <> "”") <> " in their title or URL "
        "are listed. "
        a_ [href_ (listAddress bearer unsearched)] "Clear the search"
  where
    offered = maybe id Set.insert tag tags
    unsearched = view{viewLimits = noLimits, viewPage = 1}

{- | The name of the selected list with its page and limits.
Only the name of the application follows the tag, because nothing in a title could keep its characters from changing the direction of the text after it.
For the same reason, the searched text can change how the tag is shown.
-}
listTitle :: Listing article -> Text
listTitle listing = pageTitle name page (listingPages listing) <> describeLimits limits
  where
    View chosen limits page = listingView listing
    name = case chosen of
        OnlyUnread -> "Unread articles"
        Everything -> "All articles"

describeLimits :: Limits -> Text
describeLimits (Limits tag text) = foldMap ((", search " <>) . renderSearchText) text <> foldMap ((", tag " <>) . renderTag) tag
