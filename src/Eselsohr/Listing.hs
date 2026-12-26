{- |
Module      : Eselsohr.Listing
Description : The lists of a collection, their pages, and the arithmetic between them

A collection has two lists, the unread and all of its articles, both newest first and by identifier for articles of the same time.
A t'View' selects one page of a list, counted from 1, and its t'Limits' can restrict the list to a tag, a searched text, or both.
Storage looks for this text in titles and in the first 500 characters of URLs, without regard to case.

A list gets shorter while its holder works through it, so 'existingView' turns a number after the last page into the last one.
An empty list has one page without articles.

> let sizes = Sizes{sizeUnread = 70, sizeAll = 120}
> existingView sizes (unlimited OnlyUnread 9) == unlimited OnlyUnread 2
> viewAt (unlimited OnlyUnread 1) (Position Nothing (Just 119) 119) == unlimited Everything 3
-}
module Eselsohr.Listing
    ( -- * Views
      View (..)
    , unlimited
    , Filter (..)
    , Limits (..)
    , noLimits
    , SearchText
    , mkSearchText
    , renderSearchText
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
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (Tag, TitleError, mkTitle, renderTitle)
import Eselsohr.Id (ArticleId)
import Eselsohr.WebUrl (WebUrl)

------------------------------------------------------------------------
-- Views
------------------------------------------------------------------------

data View = View
    { viewFilter :: Filter
    , viewLimits :: Limits
    , viewPage :: Int
    }
    deriving stock (Eq, Show)

unlimited :: Filter -> Int -> View
unlimited chosen = View chosen noLimits

data Filter = OnlyUnread | Everything
    deriving stock (Eq, Show, Enum, Bounded)

-- | What every listed article has to match, if given.
data Limits = Limits
    { limitTag :: Maybe Tag
    , limitText :: Maybe SearchText
    -- ^ A text that the title or the URL contains.
    }
    deriving stock (Eq, Show)

noLimits :: Limits
noLimits = Limits Nothing Nothing

newtype SearchText = SearchText Text
    deriving stock (Eq, Show)

-- | Only the first 100 characters count, normalized like a title.
mkSearchText :: Text -> Either TitleError SearchText
mkSearchText = fmap (SearchText . renderTitle) . mkTitle . Text.take 100

renderSearchText :: SearchText -> Text
renderSearchText (SearchText text) = text

-- | An article that matters for a listing, although the view doesn’t say where it is.
data Focus
    = -- | List the page of this article instead, from the first list that contains it: the chosen one, all articles within the limits, or all articles.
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
    -- ^ All articles of the collection, whatever the limits.
    , listingTags :: Set Tag
    -- ^ The most used tags of the collection, at most 200, without malformed ones.
    , listingBefore :: Maybe article
    , listingArticles :: [article]
    , listingAfter :: Maybe article
    , listingFound :: Maybe (View, article)
    -- ^ The article of a 'FindUrl' with its page.
    }
    deriving stock (Eq, Functor, Foldable, Traversable)

-- | The numbers of articles within the limits of a view.
data Sizes = Sizes
    { sizeUnread :: Int
    , sizeAll :: Int
    }
    deriving stock (Eq)

listingPages :: Listing article -> Int
listingPages listing = pageCount (listingSizes listing) (viewFilter (listingView listing))

-- | Each article of the page with the one at which the holder continues once it has left the list: the next one of the whole list, or the previous one for the last of the list.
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

existingView :: Sizes -> View -> View
existingView sizes view = view{viewPage = max 1 (min (pageCount sizes (viewFilter view)) (viewPage view))}

-- | How many articles come before an article in each list, if the list contains it.
data Position = Position
    { positionUnread :: Maybe Int
    -- ^ Among the unread articles within the limits of a view.
    , positionAll :: Maybe Int
    -- ^ Among all articles within these limits.
    , positionTotal :: Int
    }

-- | The page of an article in the first list that contains it: that of the view, all articles within its limits, or all articles.
viewAt :: View -> Position -> View
viewAt (View chosen limits _) position = case (chosen, positionUnread position, positionAll position) of
    (OnlyUnread, Just before, _) -> View OnlyUnread limits (pageOf before)
    (_, _, Just before) -> View Everything limits (pageOf before)
    _ -> unlimited Everything (pageOf (positionTotal position))
  where
    pageOf before = before `div` pageSize + 1

-- | The window that storage selects contains an existing page and the articles beside it: how many articles come before this window, and how many it contains.
pageWindow :: Sizes -> View -> (Int, Int)
pageWindow sizes (View chosen _ page) = (start, end - start)
  where
    start = max 0 (pageSize * (page - 1) - 1)
    end = min (listSize sizes chosen) (pageSize * page + 1)

-- | Separate the page with this number from the articles beside it.
splitWindow :: Int -> [article] -> (Maybe article, [article], Maybe article)
splitWindow page selected = case splitAt pageSize rest of
    (articles, after) -> (listToMaybe before, articles, listToMaybe after)
  where
    (before, rest) = splitAt (if page > 1 then 1 else 0) selected
