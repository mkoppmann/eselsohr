{- |
Module      : ListingModel
Description : The listings that the Store should return

'listingOf' computes a t'Listing' from all articles of a collection by filtering, sorting, and splitting lists, without the arithmetic of "Eselsohr.Listing".
The storage tests compare the Store with it, and the web tests render its listings, so both rely on the same definition.
The first argument returns the article in a value, such as one with a revision.
-}
module ListingModel (listingOf, newestFirst) where

import Data.List (elemIndex, find, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Eselsohr.Article (Article (..), ArticleState (..), tagList)
import Eselsohr.Listing (Filter (..), Focus (..), Listing (..), Sizes (..), View (..))

listingOf :: (stored -> Article) -> [stored] -> View -> Maybe Focus -> Listing stored
listingOf article collection requested focus =
    Listing
        { listingView = View chosen tag page
        , listingSizes = Sizes (length (list OnlyUnread tag)) (length (list Everything tag))
        , listingTotal = length collection
        , listingTags = Set.fromList (take 200 (sortOn (\used -> (Down (Map.lookup used numbers), used)) (Map.keys numbers)))
        , listingBefore = if page == 1 then Nothing else Just (last before)
        , listingArticles = shown
        , listingAfter = listToMaybe after
        , listingFound = named
        }
  where
    list selected limit = [stored | stored <- newestFirst article collection, selected == Everything || articleState (article stored) == Unread, all (`elem` tagsOf stored) limit]
    tagsOf = tagList . articleTags . article
    numbers = Map.fromListWith (+) [(used, 1 :: Int) | stored <- collection, used <- tagsOf stored]
    pages = max 1 ((length (list chosen tag) + 49) `div` 50)
    (before, rest) = splitAt (50 * (page - 1)) (list chosen tag)
    (shown, after) = splitAt 50 rest

    View chosen tag wanted = fromMaybe requested $ case focus of
        Just (ShowArticle identifier) -> firstPlace identifier [(viewFilter requested, viewTag requested), (Everything, viewTag requested), (Everything, Nothing)]
        _ -> Nothing
    page = max 1 (min pages wanted)
    named = case focus of
        Just (FindUrl url) -> do
            stored <- find ((== url) . articleUrl . article) collection
            place <- firstPlace (articleId (article stored)) [(Everything, Nothing)]
            pure (place, stored)
        _ -> Nothing

    -- The page of an article in the first of these lists that contains it.
    firstPlace identifier lists = listToMaybe [View selected limit (index `div` 50 + 1) | (selected, limit) <- lists, Just index <- [elemIndex identifier (map (articleId . article) (list selected limit))]]

-- | Newest first, and by identifier for the same time.
newestFirst :: (stored -> Article) -> [stored] -> [stored]
newestFirst article = sortOn ((\value -> (Down (articleCreatedAt value), articleId value)) . article)
