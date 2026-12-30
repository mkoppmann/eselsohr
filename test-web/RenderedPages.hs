{- |
Module      : RenderedPages
Description : The page of a bearer without a server

'renderedPage' shows a page for any grant and any articles, also ones that no storage could contain.
-}
module RenderedPages (plainPage, renderedPage, summaryOf, summaryAt, only, search) where

import Assertions (valid)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.List (find)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Eselsohr.Article (Article (..), mkTag)
import Eselsohr.Capability (GrantSnapshot (..), Permission (..), Permissions, Scope (..))
import Eselsohr.Id (parseCapabilityId)
import Eselsohr.Listing (Focus (..), Limits (..), View, mkSearchText)
import Eselsohr.Store (DescribedGrant (..), GrantSummary (..), Revised (..), summarize)
import Eselsohr.Web.BearerPage (Occasion (..), Readable (..), renderBearerPage)
import Eselsohr.Web.Form (AddInput (..), AddProblem (..), TitleRule (..), rejectedArticle)
import Eselsohr.WebUrl (parseWebUrl)
import ListingModel (listingOf)
import WebFixtures (day)

-- | The page without a notice or a rejected submission, on which a new article needs a title.
plainPage :: (TitleRule, Occasion)
plainPage = (TitleRequired, Visited [] Nothing)

{- | The page of the bearer @token@ with this grant, whose scope contains the articles, for a rule about the title of a new article and for an occasion.
Like the handler, it lists the page of a rejected edit’s article instead of the view, and names the article of a stored URL.
-}
renderedPage :: (TitleRule, Occasion) -> View -> GrantSummary -> [Revised Article] -> ByteString
renderedPage (titleRule, occasion) view grant articles = LazyByteString.toStrict (renderBearerPage "token" titleRule occasion (DescribedGrant (day 0) grant) readable)
  where
    readable
        | ReadArticles `Set.notMember` summaryPermissions grant = NothingReadable
        | otherwise = case summaryScope grant of
            WholeCollection -> ReadableCollection (listingOf revisedValue articles view focus)
            OneArticle identifier -> ReadableArticle (find ((== identifier) . articleId . revisedValue) articles)
    focus = case occasion of
        EditRejected edit -> Just (ShowArticle (rejectedArticle edit))
        AdditionRejected input StoredUrl -> Just (FindUrl (valid (parseWebUrl (Text.strip (inputUrl input)))))
        _ -> Nothing

-- | The description of a grant at depth one, below which are three more.
summaryOf :: Permissions -> Scope -> Maybe UTCTime -> GrantSummary
summaryOf = summaryAt 1

summaryAt :: Int -> Permissions -> Scope -> Maybe UTCTime -> GrantSummary
summaryAt depth permissions scope deadline = summarize (GrantSnapshot identifier Nothing scope permissions deadline depth Nothing Nothing)
  where
    identifier = valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174001")

only :: Text -> Limits
only name = Limits (Just (valid (mkTag name))) Nothing

search :: Text -> Limits
search = Limits Nothing . Just . valid . mkSearchText
