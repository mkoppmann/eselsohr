{- |
Module      : Eselsohr.Web.View
Description : The lists of a collection and their pages

A reader of a whole collection sees one page of a list at a time, and a t'View' says which one: a t'Filter' chooses the list of the unread or of all articles, and a number the page, starting at 1.
It is part of the address of the page.
'parseView' reads it from the query of a request, and 'renderView' writes it as the query of a link, a form, or a redirect, which is empty for the first page of the unread articles.
'renderAdded' is the query after an addition, which selects the first page of a list, where the new article is, and adds the flag @added@.

Every query gives a view, because addresses are shortened by hand and extended by other applications.
The name @all@ chooses all articles, whatever its value is, and the first @page@ counts.
A page number that isn’t a positive number stands for the first page, and all other parameters are ignored.

'cutList' takes the articles of the collection and returns the t'Listing' of a view, with at most 50 articles, newest first.
A number after the last page gives the last one, since a list gets shorter while its holder works through it.
Articles of the same time are ordered by their identifier, because the Store returns them in no defined order, and an article could otherwise appear on two pages or on none.
Each article comes with its neighbor, at which a holder continues after the article has left the list.

'pageWith' finds the page that lists an article, for a link to it or for a message about it.
-}
module Eselsohr.Web.View
    ( View (..)
    , Filter (..)
    , parseView
    , renderView
    , renderAdded
    , Listing (..)
    , cutList
    , pageWith
    ) where

import Control.Monad (join)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Char (digitToInt, isDigit)
import Data.Foldable (asum)
import Data.List (elemIndex, sortOn)
import Data.Maybe (listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (Article (..), ArticleState (..))
import Eselsohr.Id (ArticleId)
import Eselsohr.Store (Revised (..))
import Network.HTTP.Types (Query)

data View = View
    { viewFilter :: Filter
    , viewPage :: Int
    }
    deriving stock (Eq, Show)

data Filter = OnlyUnread | Everything
    deriving stock (Eq, Show, Enum, Bounded)

------------------------------------------------------------------------
-- Addresses
------------------------------------------------------------------------

parseView :: Query -> View
parseView query = View chosen (maybe 1 parsePage (join (lookup "page" query)))
  where
    chosen = if any ((== "all") . fst) query then Everything else OnlyUnread

-- The number stops growing far beyond the last page of any collection, so it can’t overflow.
parsePage :: ByteString -> Int
parsePage text
    | Char8.all isDigit text = max 1 (Char8.foldl' (\number digit -> min 1000000 (10 * number + digitToInt digit)) 0 text)
    | otherwise = 1

renderView :: View -> Text
renderView = renderQuery . viewParameters

-- | The query of the first page of a list with the notice after an addition.
renderAdded :: Filter -> Text
renderAdded chosen = renderQuery (viewParameters (View chosen 1) <> ["added"])

viewParameters :: View -> [Text]
viewParameters (View chosen page) = ["all" | chosen == Everything] <> ["page=" <> Text.show page | page > 1]

renderQuery :: [Text] -> Text
renderQuery = \case
    [] -> ""
    parameters -> "?" <> Text.intercalate "&" parameters

------------------------------------------------------------------------
-- Lists
------------------------------------------------------------------------

-- | One page of a list, and the size of both lists.
data Listing = Listing
    { listingView :: View
    -- ^ The view with the number of a page that exists.
    , listingPages :: Int
    , listingArticles :: [(Revised Article, Maybe ArticleId)]
    -- ^ Each article with the next one of the whole list, or the previous one for the last, unless it is the only one.
    , listingUnread :: Int
    , listingAll :: Int
    }

cutList :: View -> [Revised Article] -> Listing
cutList (View chosen page) articles =
    Listing
        { listingView = View chosen number
        , listingPages = pages
        , listingArticles = take pageSize (drop (pageSize * (number - 1)) (zip selected neighbors))
        , listingUnread = length (select OnlyUnread articles)
        , listingAll = length articles
        }
  where
    selected = select chosen articles
    neighbors = map Just (drop 1 identifiers) <> [listToMaybe (drop 1 (reverse identifiers))]
    identifiers = map (articleId . revisedValue) selected
    pages = max 1 ((length selected + pageSize - 1) `div` pageSize)
    number = min pages page

-- | The page that lists the article, among all articles if the chosen list doesn’t contain it, or 'Nothing' if none does.
pageWith :: Filter -> ArticleId -> [Revised Article] -> Maybe View
pageWith chosen identifier articles = asum [View list . (+ 1) . (`div` pageSize) <$> position list | list <- [chosen, Everything]]
  where
    position list = elemIndex identifier (map (articleId . revisedValue) (select list articles))

-- | The articles of a list in its order.
select :: Filter -> [Revised Article] -> [Revised Article]
select chosen = sortOn (order . revisedValue) . filter (included . revisedValue)
  where
    order article = (Down (articleCreatedAt article), articleId article)
    included article = chosen == Everything || articleState article == Unread

pageSize :: Int
pageSize = 50
