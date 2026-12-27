{-# LANGUAGE RecordWildCards #-}

{- |
Module      : Eselsohr.Store.SQLite.Codec
Description : SQLite rows and checked conversions for articles and grants

The rows describe SQL columns, and separate conversions validate their contents.
A read also returns the tags of an article and the permissions of a grant, while a write leaves them out, because they have tables of their own, and adds the folded title.

Encoding rejects values that storage can’t represent, such as a time with a fraction of a microsecond.
-}
module Eselsohr.Store.SQLite.Codec
    ( -- * Stored values and SQL rows
      ArticleRow (..)
    , GrantRow (..)
    , StoredArticle (..)
    , StoredGrant (..)

      -- * Row conversions
    , toArticleRow
    , fromArticleRow
    , toGrantRow
    , fromGrantRow
    , fromTitleText
    , fromTagText
    , fromLinkNameText
    , foldText

      -- * Identifier encoding
    , toCollectionBytes
    , toArticleBytes
    , toCapabilityBytes
    , fromCollectionBytes
    , fromCapabilityBytes
    , fromArticleBytes

      -- * Timestamp encoding
    , wholeMicroseconds
    , toTimestamp
    , fromTimestamp

      -- * Conversion errors
    , CodecError (..)
    , catchConversionErrors
    ) where

import Control.Exception (Handler (..), catches)
import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.Bits (toIntegralSized)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Int (Int64)
import Data.List (find)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding.Error (UnicodeException)
import Data.Time (Day (..), UTCTime (..), diffTimeToPicoseconds, picosecondsToDiffTime)
import Data.UUID.Types (UUID)
import Data.UUID.Types qualified as UUID
import Database.SQLite.Simple (FromRow (..), ResultError, ToRow (..), field)
import Eselsohr.Article
import Eselsohr.Capability (GrantSnapshot (..), OneTime (..), Permission (..), Scope (..), hasValidShape, maxDelegationDepth)
import Eselsohr.Id
import Eselsohr.Link (LinkName, mkLinkName, renderLinkName)
import Eselsohr.WebUrl (parseWebUrl, renderWebUrl)

------------------------------------------------------------------------
-- Stored values and SQL rows
------------------------------------------------------------------------

data ArticleRow = ArticleRow
    { rowArticleId :: ByteString
    , rowTitle :: Text
    , rowUrl :: Text
    , rowTags :: Text
    , rowState :: Text
    , rowCreatedAt :: Int64
    , rowRevision :: Int64
    }
    deriving stock (Eq)

instance FromRow ArticleRow where
    fromRow = ArticleRow <$> field <*> field <*> field <*> field <*> field <*> field <*> field

instance ToRow ArticleRow where
    toRow ArticleRow{..} = toRow (rowArticleId, rowTitle, foldText rowTitle, rowUrl, rowState, rowCreatedAt, rowRevision)

data GrantRow = GrantRow
    { rowGrantId :: ByteString
    , rowTokenHash :: ByteString
    , rowParentId :: Maybe ByteString
    , rowScopeArticleId :: Maybe ByteString
    , rowExpiresAt :: Maybe Int64
    , rowDepth :: Int64
    , rowPetname :: Maybe Text
    , rowOneTime :: Maybe Text
    , rowAdditionsLeft :: Maybe Int64
    , rowPermissions :: [Text]
    }
    deriving stock (Eq)

-- | The last column contains the permissions, separated by single spaces, or nothing if there are none.
instance FromRow GrantRow where
    fromRow = GrantRow <$> field <*> field <*> field <*> field <*> field <*> field <*> field <*> field <*> field <*> (maybe [] (Text.splitOn " ") <$> field)

instance ToRow GrantRow where
    toRow GrantRow{..} = toRow (rowGrantId, rowTokenHash, rowParentId, rowScopeArticleId, rowExpiresAt, rowDepth, rowPetname, rowOneTime, rowAdditionsLeft)

data StoredArticle = StoredArticle
    { storedArticle :: Article
    , storedRevision :: Integer
    }
    deriving stock (Eq)

data StoredGrant = StoredGrant
    { storedGrant :: GrantSnapshot
    , storedTokenHash :: ByteString
    , storedPetname :: Maybe Text
    }
    deriving stock (Eq)

------------------------------------------------------------------------
-- Row conversions
------------------------------------------------------------------------

toArticleRow :: StoredArticle -> Either CodecError ArticleRow
toArticleRow StoredArticle{storedArticle = Article{..}, ..} = do
    created <- toTimestamp articleCreatedAt
    unless (storedRevision >= 0) (Left UnrepresentableValue)
    revision <- toInt64 storedRevision

    pure
        ArticleRow
            { rowArticleId = toArticleBytes articleId
            , rowTitle = renderTitle articleTitle
            , rowUrl = renderWebUrl articleUrl
            , rowTags = renderTags articleTags
            , rowState = stateText articleState
            , rowCreatedAt = created
            , rowRevision = revision
            }

fromArticleRow :: ArticleRow -> Either CodecError StoredArticle
fromArticleRow ArticleRow{..} = do
    identifier <- fromArticleBytes rowArticleId
    title <- fromTitleText rowTitle
    url <- first (const InvalidValue) $ parseWebUrl rowUrl
    unless (renderWebUrl url == rowUrl && rowRevision >= 0) (Left InvalidValue)
    tags <- normalized parseTags renderTags rowTags
    state <- named stateText rowState

    pure
        StoredArticle
            { storedArticle =
                Article
                    { articleId = identifier
                    , articleTitle = title
                    , articleUrl = url
                    , articleTags = tags
                    , articleState = state
                    , articleCreatedAt = fromTimestamp rowCreatedAt
                    }
            , storedRevision = toInteger rowRevision
            }

fromTitleText :: Text -> Either CodecError Title
fromTitleText = normalized mkTitle renderTitle

fromTagText :: Text -> Either CodecError Tag
fromTagText = normalized mkTag renderTag

-- | The petname of a grant as the name of a link.
fromLinkNameText :: Text -> Either CodecError LinkName
fromLinkNameText = normalized mkLinkName renderLinkName

normalized :: (Text -> Either e a) -> (a -> Text) -> Text -> Either CodecError a
normalized make render stored = case make stored of
    Right value | render value == stored -> Right value
    _ -> Left InvalidValue

-- | A text without the difference between upper and lower case, also for letters outside of ASCII, which SQLite doesn’t know.
foldText :: Text -> Text
foldText = Text.toCaseFold

toGrantRow :: StoredGrant -> Either CodecError GrantRow
toGrantRow StoredGrant{storedGrant = grant@GrantSnapshot{..}, ..} = do
    unless (hasValidShape grant && ByteString.length storedTokenHash == 32) (Left InvalidValue)
    expires <- traverse toTimestamp grantExpiresAt

    pure
        GrantRow
            { rowGrantId = toCapabilityBytes grantId
            , rowTokenHash = storedTokenHash
            , rowParentId = toCapabilityBytes <$> grantParentId
            , rowScopeArticleId = case grantScope of
                WholeCollection -> Nothing
                OneArticle article -> Just (toArticleBytes article)
            , rowExpiresAt = expires
            , rowDepth = fromIntegral grantDepth
            , rowPetname = storedPetname
            , rowOneTime = oneTimeText <$> grantOneTime
            , rowAdditionsLeft = fromIntegral <$> grantAdditionsLeft
            , rowPermissions = map permissionText (Set.toAscList grantPermissions)
            }

fromGrantRow :: GrantRow -> Either CodecError StoredGrant
fromGrantRow GrantRow{..} = do
    unless (ByteString.length rowTokenHash == 32 && rowDepth >= 0 && rowDepth <= fromIntegral maxDelegationDepth) (Left InvalidValue)
    identifier <- fromCapabilityBytes rowGrantId
    parent <- traverse fromCapabilityBytes rowParentId
    scope <- maybe (Right WholeCollection) (fmap OneArticle . fromArticleBytes) rowScopeArticleId
    permissions <- traverse (named permissionText) rowPermissions
    oneTime <- traverse (named oneTimeText) rowOneTime
    additions <- traverse (maybe (Left InvalidValue) Right . toIntegralSized) rowAdditionsLeft

    let permissionSet = Set.fromList permissions
        grant =
            GrantSnapshot
                { grantId = identifier
                , grantParentId = parent
                , grantScope = scope
                , grantPermissions = permissionSet
                , grantExpiresAt = fromTimestamp <$> rowExpiresAt
                , grantDepth = fromIntegral rowDepth
                , grantOneTime = oneTime
                , grantAdditionsLeft = additions
                }
    unless (Set.size permissionSet == length permissions && hasValidShape grant) (Left InvalidValue)
    pure StoredGrant{storedGrant = grant, storedTokenHash = rowTokenHash, storedPetname = rowPetname}

-- | The value that has this name in storage.
named :: (Bounded a, Enum a) => (a -> Text) -> Text -> Either CodecError a
named nameOf name = maybe (Left InvalidValue) Right (find ((== name) . nameOf) [minBound .. maxBound])

stateText :: ArticleState -> Text
stateText Unread = "unread"
stateText Read = "read"

oneTimeText :: OneTime -> Text
oneTimeText Unopened = "unopened"
oneTimeText Opened = "opened"

permissionText :: Permission -> Text
permissionText = \case
    ReadArticles -> "read"
    AddArticles -> "add"
    ChangeTitles -> "title"
    ChangeTags -> "tags"
    ChangeReadState -> "state"
    DeleteArticles -> "delete"
    Delegate -> "delegate"
    InspectLinks -> "inspect"
    RevokeLinks -> "revoke"

------------------------------------------------------------------------
-- Identifier encoding
------------------------------------------------------------------------

toCollectionBytes :: CollectionId -> ByteString
toCollectionBytes = toUuidBytes . collectionUuid

toArticleBytes :: ArticleId -> ByteString
toArticleBytes = toUuidBytes . articleUuid

toCapabilityBytes :: CapabilityId -> ByteString
toCapabilityBytes = toUuidBytes . capabilityUuid

fromCollectionBytes :: ByteString -> Either CodecError CollectionId
fromCollectionBytes = fromUuidBytes parseCollectionId

fromCapabilityBytes :: ByteString -> Either CodecError CapabilityId
fromCapabilityBytes = fromUuidBytes parseCapabilityId

fromArticleBytes :: ByteString -> Either CodecError ArticleId
fromArticleBytes = fromUuidBytes parseArticleId

toUuidBytes :: UUID -> ByteString
toUuidBytes = Lazy.toStrict . UUID.toByteString

fromUuidBytes :: (Text -> Either IdError a) -> ByteString -> Either CodecError a
fromUuidBytes parse bytes = do
    unless (ByteString.length bytes == 16) (Left InvalidValue)
    uuid <- maybe (Left InvalidValue) Right . UUID.fromByteString $ Lazy.fromStrict bytes
    first (const InvalidValue) . parse $ UUID.toText uuid

------------------------------------------------------------------------
-- Timestamp encoding
------------------------------------------------------------------------

-- | Drop the fraction of a microsecond that a timestamp can’t represent.
wholeMicroseconds :: UTCTime -> UTCTime
wholeMicroseconds (UTCTime day time) = UTCTime day (picosecondsToDiffTime (diffTimeToPicoseconds time `div` 1000000 * 1000000))

-- | Encode Unix microseconds, and reject a time within a leap second.
toTimestamp :: UTCTime -> Either CodecError Int64
toTimestamp (UTCTime (ModifiedJulianDay day) time) = do
    let picos = diffTimeToPicoseconds time
    unless (picos >= 0 && picos < 86400 * 10 ^ (12 :: Int) && picos `mod` 1000000 == 0) (Left UnrepresentableValue)
    toInt64 ((day - 40587) * 86400000000 + picos `div` 1000000)

fromTimestamp :: Int64 -> UTCTime
fromTimestamp micros =
    let (days, remainder) = toInteger micros `divMod` 86400000000
     in UTCTime (ModifiedJulianDay (days + 40587)) (picosecondsToDiffTime (remainder * 1000000))

toInt64 :: Integer -> Either CodecError Int64
toInt64 value
    | value < toInteger (minBound :: Int64) || value > toInteger (maxBound :: Int64) = Left UnrepresentableValue
    | otherwise = Right (fromInteger value)

------------------------------------------------------------------------
-- Conversion errors
------------------------------------------------------------------------

data CodecError = InvalidValue | UnrepresentableValue
    deriving stock (Eq, Show)

-- | Replace the errors of row conversions, whose messages could expose stored values.
catchConversionErrors :: IO a -> IO (Either CodecError a)
catchConversionErrors action =
    (Right <$> action)
        `catches` [ Handler $ \(_ :: ResultError) -> pure (Left InvalidValue)
                  , Handler $ \(_ :: UnicodeException) -> pure (Left InvalidValue)
                  ]
