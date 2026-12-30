{- |
Module      : Eselsohr.Web.View
Description : The view of a list in the address of a page

A reader of a whole collection sees one page of a list at a time, and the t'View' that selects it is part of the address.
The query is empty for the first page of the unread articles.

Every query gives a view, because addresses are shortened by hand and extended by other applications.
@all@ chooses all articles, whatever its value is, and only the first @tag@, @search@, and @page@ count.
A malformed value of these, such as the empty one that the form sends for a field without a choice, counts as a missing one.

The parameters @url@ and @title@ fill the add form, so that another application can hand over a web page by opening an address.

The page with the forms for links keeps the view for the way back and names its article in the parameter @article@.
'parseShared' tells a malformed identifier apart from a missing parameter, which stands for the whole collection, so a damaged identifier never leads to a form for more than one article.

After a revocation, the address of the list of links contains the identifier and the name of the revoked link, which nothing stores anymore, and the link that followed it.
-}
module Eselsohr.Web.View
    ( parseView
    , renderView
    , renderLimits
    , viewFields

      -- * After a redirect
    , Notice (..)
    , parseNotices
    , renderAdded
    , renderOpened

      -- * An article from another application
    , parseProposed

      -- * The page with the forms for links
    , parseShared
    , renderShared

      -- * The list of links
    , Revoked (..)
    , parseRevoked
    , renderLinksQuery
    ) where

import Control.Monad (join)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Char (digitToInt, isDigit)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1, decodeUtf8')
import Eselsohr.Article (mkTag, renderTag)
import Eselsohr.Id (ArticleId, CapabilityId, parseArticleId, parseCapabilityId, renderArticleId, renderCapabilityId)
import Eselsohr.Link (LinkName, mkLinkName, renderLinkName)
import Eselsohr.Listing (Filter (..), Limits (..), View (..), mkSearchText, renderSearchText, unlimited)
import Eselsohr.Web.Form (AddInput (..))
import Network.HTTP.Types (Query, QueryText, queryTextToQuery, renderQuery)

parseView :: Query -> View
parseView query = View chosen (Limits tag text) (maybe 1 parsePage (join (lookup "page" query)))
  where
    chosen = if any ((== "all") . fst) query then Everything else OnlyUnread
    tag = parameter "tag" query >>= rightToMaybe . mkTag
    text = parameter "search" query >>= rightToMaybe . mkSearchText

-- The limit is far beyond the last page of any collection and prevents an overflow.
parsePage :: ByteString -> Int
parsePage text
    | Char8.all isDigit text = max 1 (Char8.foldl' (\number digit -> min 1000000 (10 * number + digitToInt digit)) 0 text)
    | otherwise = 1

renderView :: View -> Text
renderView = render . viewFields

-- | The query of a feed, which has one page and no choice between the lists.
renderLimits :: Limits -> Text
renderLimits limits = renderView (View OnlyUnread limits 1)

-- | What the page of the bearer tells after a redirect to it.
data Notice = ArticleSubmitted | LinkOpened
    deriving stock (Eq, Show)

parseNotices :: Query -> [Notice]
parseNotices query = [notice | (name, notice) <- [("added", ArticleSubmitted), ("opened", LinkOpened)], isJust (lookup name query)]

-- | The query of the first page of a list without limits, where a new article is, with its notice.
renderAdded :: Filter -> Text
renderAdded chosen = render (viewFields (unlimited chosen 1) <> [("added", Nothing)])

-- | The query of the first page after the opening of a one-time link.
renderOpened :: Text
renderOpened = render [("opened", Nothing)]

-- | The unchecked texts for the add form, unless there is no URL.
parseProposed :: Query -> Maybe AddInput
parseProposed query = (\url -> AddInput url (fromMaybe "" (parameter "title" query))) <$> parameter "url" query

-- | The article that the page with the forms for links is about, with 'Nothing' inside for a malformed identifier.
parseShared :: Query -> Maybe (Maybe ArticleId)
parseShared = fmap (\value -> value >>= decoded >>= parseArticleId) . lookup "article"

-- | The first value of a parameter, unless it is missing or no text.
parameter :: ByteString -> Query -> Maybe Text
parameter name query = join (lookup name query) >>= decoded

decoded :: ByteString -> Maybe Text
decoded = rightToMaybe . decodeUtf8'

rightToMaybe :: Either problem value -> Maybe value
rightToMaybe = either (const Nothing) Just

renderShared :: View -> Maybe ArticleId -> Text
renderShared view article = render (viewFields view <> [("article", Just (renderArticleId identifier)) | Just identifier <- [article]])

-- | A link that was or should have been revoked: its identifier, its name, if it has one, and the link that followed it in the list, if there was one.
data Revoked = Revoked CapabilityId (Maybe LinkName) (Maybe CapabilityId)
    deriving stock (Eq, Show)

parseRevoked :: Query -> Maybe Revoked
parseRevoked query = (\link -> Revoked link name (identifier "next")) <$> identifier "revoked"
  where
    name = parameter "name" query >>= rightToMaybe . mkLinkName
    identifier field = parameter field query >>= parseCapabilityId

-- | The query of a page of the list, maybe with what a notice about a revoked link needs.
renderLinksQuery :: Maybe Revoked -> Int -> Text
renderLinksQuery revoked page = render (pageField page <> foldMap fields revoked)
  where
    fields (Revoked link name next) =
        [("revoked", Just (renderCapabilityId link))]
            <> [("name", Just (renderLinkName known)) | Just known <- [name]]
            <> [("next", Just (renderCapabilityId following)) | Just following <- [next]]

-- | The parameters of a view, also for the hidden fields that send it with a form.
viewFields :: View -> QueryText
viewFields (View chosen (Limits tag text) page) =
    [("all", Nothing) | chosen == Everything]
        <> [("tag", Just (renderTag name)) | Just name <- [tag]]
        <> [("search", Just (renderSearchText searched)) | Just searched <- [text]]
        <> pageField page

pageField :: Int -> QueryText
pageField page = [("page", Just (Text.show page)) | page > 1]

render :: QueryText -> Text
render = decodeLatin1 . renderQuery True . queryTextToQuery
