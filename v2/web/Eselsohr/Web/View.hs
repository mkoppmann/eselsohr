{- |
Module      : Eselsohr.Web.View
Description : The view of a list in the address of a page

A reader of a whole collection sees one page of a list at a time, and the t'View' of "Eselsohr.Listing" that selects it is part of the address of the page.
'parseView' reads it from the query of a request, and 'renderView' writes it as the query of a link, a form, or a redirect, which is empty for the first page of the unread articles.
'renderAdded' is the query after an addition, which selects the first page of a list without limits, where the new article is, and adds the flag @added@.

Every query gives a view, because addresses are shortened by hand and extended by other applications.
The page with the forms for links keeps the view too, for the way back, and names the article that it is about in the parameter @article@, which 'parseShared' and 'renderShared' read and write.
An identifier that is missing there or malformed is told apart from the lack of the parameter, which stands for the whole collection, so a damaged identifier never leads to a form for more than one article.

The name @all@ chooses all articles, whatever its value is, and only the first @tag@, the first @search@, and the first @page@ count.
A tag that 'mkTag' rejects and a text that 'mkSearchText' rejects limit nothing, such as the empty ones that the form sends for a field without a choice.
A page number that isn’t a positive number stands for the first page, and all other parameters are ignored.
A rendered query contains the tag and the text percent-encoded and in their normalized form, whatever the query of the request looked like.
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

-- The number stops growing far beyond the last page of any collection, so it can’t overflow.
parsePage :: ByteString -> Int
parsePage text
    | Char8.all isDigit text = max 1 (Char8.foldl' (\number digit -> min 1000000 (10 * number + digitToInt digit)) 0 text)
    | otherwise = 1

renderView :: View -> Text
renderView = renderQuery . viewParameters

-- | The query of the first page of a list with the notice after an addition.
renderAdded :: Filter -> Text
renderAdded chosen = renderQuery (viewParameters (unlimited chosen 1) <> ["added"])

-- | The article in the query of the page with the forms for links, or 'Nothing' inside if the parameter contains no identifier.
parseShared :: Query -> Maybe (Maybe ArticleId)
parseShared = fmap (>>= accepted parseArticleId) . lookup "article"

-- | The value that a function reads from a parameter, unless the bytes are not UTF-8 or it rejects their text.
accepted :: (Text -> Either problem value) -> ByteString -> Maybe value
accepted parse bytes = either (const Nothing) Just (decodeUtf8' bytes) >>= either (const Nothing) Just . parse

-- | The query of the page with the forms for links to an article or the whole collection, opened from a view.
renderShared :: View -> Maybe ArticleId -> Text
renderShared view article = renderQuery (viewParameters view <> ["article=" <> renderArticleId identifier | Just identifier <- [article]])

viewParameters :: View -> [Text]
viewParameters = map (\(name, value) -> if Text.null value then name else name <> "=" <> encoded value) . viewFields
  where
    encoded = decodeLatin1 . urlEncode True . encodeUtf8

-- | The names and values of a view for the hidden fields of a form that sends it as its query.
viewFields :: View -> [(Text, Text)]
viewFields (View chosen (Limits limit text) page) = [("all", "") | chosen == Everything] <> [("tag", renderTag tag) | Just tag <- [limit]] <> [("search", renderSearchText searched) | Just searched <- [text]] <> [("page", Text.show page) | page > 1]

renderQuery :: [Text] -> Text
renderQuery = \case
    [] -> ""
    parameters -> "?" <> Text.intercalate "&" parameters
