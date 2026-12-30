{- |
Module      : Eselsohr.Web.Feed
Description : The newest articles of a collection for feed readers

'renderFeed' renders an Atom feed (RFC 4287), whose entries lead to the articles.
Feed readers pass on parts of a feed, so it contains neither its own address nor an identifier that Eselsohr uses.
It names the start page of the server as its website, because some feed readers would otherwise pass on the address of the feed.

A subscription ends with its link, which an entry of its own announces seven days before.
Feed readers keep an entry as they first saw it, so this one doesn’t say how much time is left.
-}
module Eselsohr.Web.Feed (renderFeed) where

import Control.Monad (forM_)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString.Base64.URL qualified as Base64Url
import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, formatTime, nominalDay)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Eselsohr.Article (Article (..), renderTag, renderTitle, tagList)
import Eselsohr.Config (PublicOrigin, renderPublicOrigin)
import Eselsohr.Id (CollectionId, renderArticleId, renderCollectionId)
import Eselsohr.Listing (Listing (..), View (..))
import Eselsohr.Store (DescribedGrant (..), GrantSummary (..), Revised (..))
import Eselsohr.Web.ArticleLists (describeLimits)
import Eselsohr.Web.View (renderLimits)
import Eselsohr.Web.Wording (renderTime)
import Eselsohr.WebUrl (renderWebUrl)
import Lucid
import Lucid.Base (makeAttribute)

-- | The feed with the articles of a listing, for a grant that can read them.
renderFeed :: PublicOrigin -> CollectionId -> DescribedGrant -> Listing (Revised Article) -> LazyByteString
renderFeed origin collection (DescribedGrant now grant) listing = renderBS $ do
    toHtmlRaw ("<?xml version=\"1.0\" encoding=\"utf-8\"?>" :: Text)
    term "feed" [makeAttribute "xmlns" "http://www.w3.org/2005/Atom"] $ do
        identifier (renderLimits limits)
        element "title" ("Eselsohr" <> describeLimits limits)
        term "link" [href_ (renderPublicOrigin origin <> "/")] ""
        forM_ (summaryExpiresAt grant) (element "subtitle" . (<> ".") . endOf)
        term "author" (element "name" "Eselsohr")
        -- Atom requires a time, and that of the request would change the ETag.
        element "updated" (timestamp (maximum (posixSecondsToUTCTime 0 : map announced ending <> map articleCreatedAt articles)))
        mapM_ endEntry ending
        mapM_ articleEntry articles
  where
    limits = viewLimits (listingView listing)
    articles = map revisedValue (listingArticles listing)
    -- The hash of the collection and what distinguishes this feed or entry from its others, as a URI (RFC 6920).
    identifier part = element "id" ("ni:///sha-256;" <> decodeLatin1 (Base64Url.encodeUnpadded (SHA256.hash (encodeUtf8 (renderCollectionId collection <> part)))))
    announced = addUTCTime (negate (7 * nominalDay))
    endOf deadline = "This feed ends on " <> renderTime deadline
    ending = [deadline | Just deadline <- [summaryExpiresAt grant], announced deadline <= now]

    endEntry deadline = term "entry" $ do
        identifier ("end=" <> timestamp deadline)
        element "title" (endOf deadline)
        element "updated" (timestamp (announced deadline))
        element "content" "Its link expires then. To continue, subscribe to another link to this collection, or ask the person who sent you this one."

    articleEntry article = term "entry" $ do
        identifier (renderArticleId (articleId article))
        element "title" (renderTitle (articleTitle article))
        term "link" [href_ (renderWebUrl (articleUrl article))] ""
        element "updated" (timestamp (articleCreatedAt article))
        forM_ (tagList (articleTags article)) $ \tag -> term "category" [makeAttribute "term" (allowed (renderTag tag))] ""

element :: Text -> Text -> Html ()
element name = term name . toHtml . allowed

-- | XML allows every character of a title or a tag except two, which would make the whole feed unreadable.
allowed :: Text -> Text
allowed = Text.map (\c -> if c `elem` ['\xFFFE', '\xFFFF'] then '\xFFFD' else c)

timestamp :: UTCTime -> Text
timestamp = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"
