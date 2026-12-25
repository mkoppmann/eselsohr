{- |
Module      : ListingModel
Description : The listings that the Store should return

'listingOf' computes a t'Listing' from all articles of a collection by filtering, sorting, and splitting lists, without the arithmetic of "Eselsohr.Listing".
The storage tests compare the Store with it, and the web tests render its listings, so both rely on the same definition.
The first argument returns the article in a value, such as one with a revision.
'isFoundIn' decides which articles a search finds, without the folded titles that storage keeps.
-}
module ListingModel (listingOf, isFoundIn, newestFirst) where

import Data.List (elemIndex, find, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (Article (..), ArticleState (..), renderTitle, tagList)
import Eselsohr.Listing (Filter (..), Focus (..), Limits (..), Listing (..), Sizes (..), View (..), noLimits, renderSearchText)
import Eselsohr.WebUrl (renderWebUrl)

listingOf :: (stored -> Article) -> [stored] -> View -> Maybe Focus -> Listing stored
listingOf article collection requested focus =
    Listing
        { listingView = View chosen limits page
        , listingSizes = Sizes (length (list OnlyUnread limits)) (length (list Everything limits))
        , listingTotal = length collection
        , listingTags = Set.fromList (take 200 (sortOn (\used -> (Down (Map.lookup used numbers), used)) (Map.keys numbers)))
        , listingBefore = if page == 1 then Nothing else Just (last before)
        , listingArticles = shown
        , listingAfter = listToMaybe after
        , listingFound = named
        }
  where
    list selected (Limits tag text) =
        [ stored
        | stored <- newestFirst article collection
        , selected == Everything || articleState (article stored) == Unread
        , all (`elem` tagsOf stored) tag
        , all ((`isFoundIn` article stored) . renderSearchText) text
        ]
    tagsOf = tagList . articleTags . article
    numbers = Map.fromListWith (+) [(used, 1 :: Int) | stored <- collection, used <- tagsOf stored]
    pages = max 1 ((length (list chosen limits) + 49) `div` 50)
    (before, rest) = splitAt (50 * (page - 1)) (list chosen limits)
    (shown, after) = splitAt 50 rest

    View chosen limits wanted = fromMaybe requested $ case focus of
        Just (ShowArticle identifier) -> firstPlace identifier [(viewFilter requested, viewLimits requested), (Everything, viewLimits requested), (Everything, noLimits)]
        _ -> Nothing
    page = max 1 (min pages wanted)
    named = case focus of
        Just (FindUrl url) -> do
            stored <- find ((== url) . articleUrl . article) collection
            place <- firstPlace (articleId (article stored)) [(Everything, noLimits)]
            pure (place, stored)
        _ -> Nothing

    -- The page of an article in the first of these lists that contains it.
    firstPlace identifier lists = listToMaybe [View selected limited (index `div` 50 + 1) | (selected, limited) <- lists, Just index <- [elemIndex identifier (map (articleId . article) (list selected limited))]]

-- | Whether a title or the first 500 characters of a URL contain a text, whose letters can have another case.
isFoundIn :: Text -> Article -> Bool
isFoundIn text article = any (Text.isInfixOf (Text.toCaseFold text) . Text.toCaseFold) [renderTitle (articleTitle article), Text.take 500 (renderWebUrl (articleUrl article))]

-- | Newest first, and by identifier for the same time.
newestFirst :: (stored -> Article) -> [stored] -> [stored]
newestFirst article = sortOn ((\value -> (Down (articleCreatedAt value), articleId value)) . article)
