{- |
Module      : Eselsohr.Web.View
Description : The view of a list in the address of a page

A reader of a whole collection sees one page of a list at a time, and the t'View' of "Eselsohr.Listing" that selects it is part of the address of the page.
'parseView' reads it from the query of a request, and 'renderView' writes it as the query of a link, a form, or a redirect, which is empty for the first page of the unread articles.
'renderAdded' is the query after an addition, which selects the first page of a list, where the new article is, and adds the flag @added@.

Every query gives a view, because addresses are shortened by hand and extended by other applications.
The name @all@ chooses all articles, whatever its value is, and the first @page@ counts.
A page number that isn’t a positive number stands for the first page, and all other parameters are ignored.
-}
module Eselsohr.Web.View
    ( parseView
    , renderView
    , renderAdded
    ) where

import Control.Monad (join)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Char (digitToInt, isDigit)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Listing (Filter (..), View (..))
import Network.HTTP.Types (Query)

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
