{- |
Module      : Eselsohr.Listing
Description : The lists of a collection, their pages, and the arithmetic between them

A collection has two lists, the unread and all of its articles, both newest first and by identifier for articles of the same time.
A t'View' selects one page of a list: a t'Filter' chooses the list, a tag can limit it to the articles that have it, and a number chooses the page, starting at 1.
'unlimited' is a view without a tag.
A t'Listing' is this page with what a reader needs around it: the sizes of both lists within the limit, the number of pages, and the articles directly before and after the page.
It also contains what doesn’t depend on the limit, the number of all articles and the tags in use.
It is a functor over its articles, since storage first returns rows that have not been checked.

A list gets shorter while its holder works through it, so 'existingView' turns a number after the last page into the last one.
An empty list has one page without articles.

A t'Focus' makes a listing depend on an article whose place its reader doesn’t know.
'viewAt' computes the page of an article from its t'Position', which is the number of articles before it in each list that contains it.

'withNeighbors' pairs each listed article with the one at which its holder continues after it has left the list.

Storage selects the 'pageWindow' of a page, which contains the page and the articles beside it, and 'splitWindow' separates them again.

> let sizes = Sizes{sizeUnread = 70, sizeAll = 120}
> existingView sizes (unlimited OnlyUnread 9) == unlimited OnlyUnread 2
> viewAt (unlimited OnlyUnread 1) (Position Nothing (Just 119) 119) == unlimited Everything 3
-}
module Eselsohr.Listing
    ( -- * Views
      View (..)
    , unlimited
    , Filter (..)
    , Focus (..)

      -- * Listings
    , Listing (..)
    , Sizes (..)
    , listingPages
    , withNeighbors

      -- * Pages
    , existingView
    , Position (..)
    , viewAt
    , pageWindow
    , splitWindow
    ) where

import Control.Applicative ((<|>))
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Eselsohr.Article (Tag)
import Eselsohr.Id (ArticleId)
import Eselsohr.WebUrl (WebUrl)

------------------------------------------------------------------------
-- Views
------------------------------------------------------------------------

data View = View
    { viewFilter :: Filter
    , viewTag :: Maybe Tag
    -- ^ The tag that every listed article has, if there is such a limit.
    , viewPage :: Int
    }
    deriving stock (Eq, Show)

-- | A page of a list without a limit.
unlimited :: Filter -> Int -> View
unlimited chosen = View chosen Nothing

data Filter = OnlyUnread | Everything
    deriving stock (Eq, Show, Enum, Bounded)

-- | An article that matters for a listing, although the view doesn’t say where it is.
data Focus
    = -- | List the page of this article instead, from the first list that contains it: the chosen one, all articles with the tag, or all articles.
      ShowArticle ArticleId
    | -- | Also return the article with this URL and its page among all articles.
      FindUrl WebUrl

------------------------------------------------------------------------
-- Listings
------------------------------------------------------------------------

data Listing article = Listing
    { listingView :: View
    -- ^ The view of the listed page, which exists.
    , listingSizes :: Sizes
    , listingTotal :: Int
    -- ^ The number of all articles of the collection.
    , listingTags :: Set Tag
    -- ^ The most used tags of the collection, at most 200, without malformed ones.
    , listingBefore :: Maybe article
    -- ^ The last article of the previous page.
    , listingArticles :: [article]
    , listingAfter :: Maybe article
    -- ^ The first article of the next page.
    , listingFound :: Maybe (View, article)
    -- ^ The article of a 'FindUrl' with its page.
    }
    deriving stock (Eq, Functor, Foldable, Traversable)

-- | The numbers of unread and of all articles within the limit of a view.
data Sizes = Sizes
    { sizeUnread :: Int
    , sizeAll :: Int
    }
    deriving stock (Eq)

-- | The number of pages of the selected list, which is at least one.
listingPages :: Listing article -> Int
listingPages listing = pageCount (listingSizes listing) (viewFilter (listingView listing))

-- | Each article of the page with the next one of the whole list, or the previous one for the last, unless it is the only one.
withNeighbors :: Listing article -> [(article, Maybe article)]
withNeighbors listing = zipWith3 (\article next previous -> (article, next <|> previous)) articles following preceding
  where
    articles = listingArticles listing
    following = map Just (drop 1 articles) <> [listingAfter listing]
    preceding = listingBefore listing : map Just articles

pageCount :: Sizes -> Filter -> Int
pageCount sizes chosen = max 1 ((listSize sizes chosen + pageSize - 1) `div` pageSize)

listSize :: Sizes -> Filter -> Int
listSize sizes = \case
    OnlyUnread -> sizeUnread sizes
    Everything -> sizeAll sizes

------------------------------------------------------------------------
-- Pages
------------------------------------------------------------------------

pageSize :: Int
pageSize = 50

-- | The view with the nearest page that exists.
existingView :: Sizes -> View -> View
existingView sizes view = view{viewPage = max 1 (min (pageCount sizes (viewFilter view)) (viewPage view))}

-- | How many articles come before an article in each list, if the list contains it.
data Position = Position
    { positionUnread :: Maybe Int
    -- ^ Among the unread articles within the limit of a view.
    , positionAll :: Maybe Int
    -- ^ Among all articles within this limit.
    , positionTotal :: Int
    }

-- | The page that lists the article at a position, from the first list that contains it: that of the view, all articles within its limit, or all articles.
viewAt :: View -> Position -> View
viewAt (View chosen tag _) position = case (chosen, positionUnread position, positionAll position) of
    (OnlyUnread, Just before, _) -> View OnlyUnread tag (pageOf before)
    (_, _, Just before) -> View Everything tag (pageOf before)
    _ -> unlimited Everything (pageOf (positionTotal position))
  where
    pageOf before = before `div` pageSize + 1

-- | How many articles of the list come before an existing page and the articles beside it, and how many articles these are.
pageWindow :: Sizes -> View -> (Int, Int)
pageWindow sizes (View chosen _ page) = (start, end - start)
  where
    start = max 0 (pageSize * (page - 1) - 1)
    end = min (listSize sizes chosen) (pageSize * page + 1)

-- | The article before the page with this number, the page, and the article after it, from the articles of the window.
splitWindow :: Int -> [article] -> (Maybe article, [article], Maybe article)
splitWindow page selected = case splitAt pageSize rest of
    (articles, after) -> (listToMaybe before, articles, listToMaybe after)
  where
    (before, rest) = splitAt (if page > 1 then 1 else 0) selected
