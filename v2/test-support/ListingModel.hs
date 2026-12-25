{- |
Module      : ListingModel
Description : The listings that the Store should return

'listingOf' computes a t'Listing' from all articles of a collection by filtering, sorting, and splitting lists, without the arithmetic of "Eselsohr.Listing".
The storage tests compare the Store with it, and the web tests render its listings, so both rely on the same definition.
The first argument returns the article in a value, such as one with a revision.
-}
module ListingModel (listingOf, newestFirst) where

import Data.List (elemIndex, find, sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Eselsohr.Article (Article (..), ArticleState (..))
import Eselsohr.Id (ArticleId)
import Eselsohr.Listing (Filter (..), Focus (..), Listing (..), Sizes (..), View (..))

listingOf :: (stored -> Article) -> [stored] -> View -> Maybe Focus -> Listing stored
listingOf article collection (View requestedList requestedPage) focus =
    Listing
        { listingView = View chosen page
        , listingSizes = Sizes (length (list OnlyUnread)) (length collection)
        , listingBefore = if page == 1 then Nothing else Just (last before)
        , listingArticles = shown
        , listingAfter = listToMaybe after
        , listingFound = named
        }
  where
    list selected = filter ((selected == Everything ||) . (== Unread) . articleState . article) (newestFirst article collection)
    pages = max 1 ((length (list chosen) + 49) `div` 50)
    (before, rest) = splitAt (50 * (page - 1)) (list chosen)
    (shown, after) = splitAt 50 rest

    View chosen wanted = fromMaybe (View requestedList requestedPage) $ case focus of
        Just (ShowArticle identifier) -> listToMaybe [View selected place | selected <- [requestedList, Everything], Just place <- [placeIn selected identifier]]
        _ -> Nothing
    page = max 1 (min pages wanted)
    named = case focus of
        Just (FindUrl url) -> do
            stored <- find ((== url) . articleUrl . article) collection
            place <- placeIn Everything (articleId (article stored))
            pure (View Everything place, stored)
        _ -> Nothing

    -- The page of an article in a list that contains it.
    placeIn :: Filter -> ArticleId -> Maybe Int
    placeIn selected identifier = (+ 1) . (`div` 50) <$> elemIndex identifier (map (articleId . article) (list selected))

-- | Newest first, and by identifier for the same time.
newestFirst :: (stored -> Article) -> [stored] -> [stored]
newestFirst article = sortOn ((\value -> (Down (articleCreatedAt value), articleId value)) . article)
