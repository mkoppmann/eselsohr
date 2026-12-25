{- |
Module      : Eselsohr.Listing
Description : The lists of a collection, their pages, and the arithmetic between them

A collection has two lists, the unread and all of its articles, both newest first and by identifier for articles of the same time.
A t'View' selects one page of a list: a t'Filter' chooses the list, and a number the page, starting at 1.
A t'Listing' is this page with what a reader needs around it: the sizes of both lists, the number of pages, and the articles directly before and after the page.
It is a functor over its articles, since storage first returns rows that have not been checked.

A list gets shorter while its holder works through it, so 'existingView' turns a number after the last page into the last one.
An empty list has one page without articles.

A t'Focus' makes a listing depend on an article whose place its reader doesn’t know.
'viewAt' computes the page of an article from its t'Position', which is the number of articles before it in each list.

'withNeighbors' pairs each listed article with the one at which its holder continues after it has left the list.

Storage selects the 'pageWindow' of a page, which contains the page and the articles beside it, and 'splitWindow' separates them again.

> let sizes = Sizes{sizeUnread = 70, sizeAll = 120}
> existingView sizes (View OnlyUnread 9) == View OnlyUnread 2
> viewAt OnlyUnread (Position Nothing 119) == View Everything 3
-}
module Eselsohr.Listing
    ( -- * Views
      View (..)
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
import Eselsohr.Id (ArticleId)
import Eselsohr.WebUrl (WebUrl)

------------------------------------------------------------------------
-- Views
------------------------------------------------------------------------

data View = View
    { viewFilter :: Filter
    , viewPage :: Int
    }
    deriving stock (Eq, Show)

data Filter = OnlyUnread | Everything
    deriving stock (Eq, Show, Enum, Bounded)

-- | An article that matters for a listing, although the view doesn’t say where it is.
data Focus
    = -- | List the page of this article instead, among all articles if the chosen list doesn’t contain it.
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
    , listingBefore :: Maybe article
    -- ^ The last article of the previous page.
    , listingArticles :: [article]
    , listingAfter :: Maybe article
    -- ^ The first article of the next page.
    , listingFound :: Maybe (View, article)
    -- ^ The article of a 'FindUrl' with its page.
    }
    deriving stock (Eq, Functor, Foldable, Traversable)

-- | The numbers of unread and of all articles.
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
existingView sizes (View chosen page) = View chosen (max 1 (min (pageCount sizes chosen) page))

-- | How many articles come before an article in each list, if the list contains it.
data Position = Position
    { positionUnread :: Maybe Int
    , positionAll :: Int
    }

-- | The page that lists the article at a position, among all articles if the chosen list doesn’t contain it.
viewAt :: Filter -> Position -> View
viewAt chosen position = case (chosen, positionUnread position) of
    (OnlyUnread, Just before) -> View OnlyUnread (pageOf before)
    _ -> View Everything (pageOf (positionAll position))
  where
    pageOf before = before `div` pageSize + 1

-- | How many articles of the list come before an existing page and the articles beside it, and how many articles these are.
pageWindow :: Sizes -> View -> (Int, Int)
pageWindow sizes (View chosen page) = (start, end - start)
  where
    start = max 0 (pageSize * (page - 1) - 1)
    end = min (listSize sizes chosen) (pageSize * page + 1)

-- | The article before the page with this number, the page, and the article after it, from the articles of the window.
splitWindow :: Int -> [article] -> (Maybe article, [article], Maybe article)
splitWindow page selected = case splitAt pageSize rest of
    (articles, after) -> (listToMaybe before, articles, listToMaybe after)
  where
    (before, rest) = splitAt (if page > 1 then 1 else 0) selected
