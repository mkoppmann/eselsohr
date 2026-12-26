{- |
Module      : Eselsohr.Web.View
Description : The view of a list in the address of a page

A reader of a whole collection sees one page of a list at a time, and the t'View' that selects it is part of the address.
The query is empty for the first page of the unread articles.

Every query gives a view, because addresses are shortened by hand and extended by other applications.
@all@ chooses all articles, whatever its value is, and only the first @tag@, @search@, and @page@ count.
A malformed value of these, such as the empty one that the form sends for a field without a choice, counts as a missing one.

The page with the forms for links keeps the view for the way back and names its article in the parameter @article@.
'parseShared' tells a malformed identifier apart from a missing parameter, which stands for the whole collection, so a damaged identifier never leads to a form for more than one article.
-}
module Eselsohr.Web.View
    ( parseView
    , renderView
    , viewFields
    , renderAdded
    , parseShared
    , renderShared
    ) where

import Control.Monad (join)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Char (digitToInt, isDigit)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1, decodeUtf8', encodeUtf8)
import Eselsohr.Article (mkTag, renderTag)
import Eselsohr.Id (ArticleId, parseArticleId, renderArticleId)
import Eselsohr.Listing (Filter (..), Limits (..), View (..), mkSearchText, renderSearchText, unlimited)
import Network.HTTP.Types (Query, urlEncode)

parseView :: Query -> View
parseView query = View chosen (Limits tag text) (maybe 1 parsePage (join (lookup "page" query)))
  where
    chosen = if any ((== "all") . fst) query then Everything else OnlyUnread
    tag = join (lookup "tag" query) >>= accepted mkTag
    text = join (lookup "search" query) >>= accepted mkSearchText

-- The limit is far beyond the last page of any collection and prevents an overflow.
parsePage :: ByteString -> Int
parsePage text
    | Char8.all isDigit text = max 1 (Char8.foldl' (\number digit -> min 1000000 (10 * number + digitToInt digit)) 0 text)
    | otherwise = 1

renderView :: View -> Text
renderView = renderQuery . viewParameters

-- | The query of the first page of a list without limits, where a new article is, with the notice after an addition.
renderAdded :: Filter -> Text
renderAdded chosen = renderQuery (viewParameters (unlimited chosen 1) <> ["added"])

-- | The article that the page with the forms for links is about, with 'Nothing' inside for a malformed identifier.
parseShared :: Query -> Maybe (Maybe ArticleId)
parseShared = fmap (>>= accepted parseArticleId) . lookup "article"

accepted :: (Text -> Either problem value) -> ByteString -> Maybe value
accepted parse bytes = either (const Nothing) Just (decodeUtf8' bytes) >>= either (const Nothing) Just . parse

renderShared :: View -> Maybe ArticleId -> Text
renderShared view article = renderQuery (viewParameters view <> ["article=" <> renderArticleId identifier | Just identifier <- [article]])

viewParameters :: View -> [Text]
viewParameters = map (\(name, value) -> if Text.null value then name else name <> "=" <> encoded value) . viewFields
  where
    encoded = decodeLatin1 . urlEncode True . encodeUtf8

-- | The names and values of the hidden fields that send a view with a form.
viewFields :: View -> [(Text, Text)]
viewFields (View chosen (Limits limit text) page) = [("all", "") | chosen == Everything] <> [("tag", renderTag tag) | Just tag <- [limit]] <> [("search", renderSearchText searched) | Just searched <- [text]] <> [("page", Text.show page) | page > 1]

renderQuery :: [Text] -> Text
renderQuery = \case
    [] -> ""
    parameters -> "?" <> Text.intercalate "&" parameters
