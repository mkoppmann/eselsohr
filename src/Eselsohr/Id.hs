{- |
Module      : Eselsohr.Id
Description : Distinct UUIDv4 identifiers for collections, articles, and grants

The types keep identifiers apart that share the same representation.
Their parsers only accept what the renderers write, lowercase UUIDv4 text with hyphens.
-}
module Eselsohr.Id
    ( CollectionId
    , ArticleId
    , CapabilityId
    , parseCollectionId
    , parseArticleId
    , parseCapabilityId
    , renderCollectionId
    , renderArticleId
    , renderCapabilityId
    , collectionUuid
    , articleUuid
    , capabilityUuid
    ) where

import Control.Monad (guard)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID.Types (UUID)
import Data.UUID.Types qualified as UUID

newtype CollectionId = CollectionId UUID
    deriving stock (Eq, Ord, Show)

newtype ArticleId = ArticleId UUID
    deriving stock (Eq, Ord, Show)

newtype CapabilityId = CapabilityId UUID
    deriving stock (Eq, Ord, Show)

parseCollectionId :: Text -> Maybe CollectionId
parseCollectionId = fmap CollectionId . parseUuid

parseArticleId :: Text -> Maybe ArticleId
parseArticleId = fmap ArticleId . parseUuid

parseCapabilityId :: Text -> Maybe CapabilityId
parseCapabilityId = fmap CapabilityId . parseUuid

renderCollectionId :: CollectionId -> Text
renderCollectionId (CollectionId uuid) = UUID.toText uuid

renderArticleId :: ArticleId -> Text
renderArticleId (ArticleId uuid) = UUID.toText uuid

renderCapabilityId :: CapabilityId -> Text
renderCapabilityId (CapabilityId uuid) = UUID.toText uuid

collectionUuid :: CollectionId -> UUID
collectionUuid (CollectionId uuid) = uuid

articleUuid :: ArticleId -> UUID
articleUuid (ArticleId uuid) = uuid

capabilityUuid :: CapabilityId -> UUID
capabilityUuid (CapabilityId uuid) = uuid

parseUuid :: Text -> Maybe UUID
parseUuid input = do
    guard (Text.compareLength input 36 == EQ && version == "4" && variant `elem` ["8", "9", "a", "b"])
    uuid <- UUID.fromText input
    uuid <$ guard (UUID.toText uuid == input)
  where
    version = Text.take 1 (Text.drop 14 input)
    variant = Text.take 1 (Text.drop 19 input)
