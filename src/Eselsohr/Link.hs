{- |
Module      : Eselsohr.Link
Description : Requests for new links, the grants that they propose, and the values that open one-time links

A t'LinkRequest' is what a holder may choose for a new link.
It names neither the collection nor the parent, because both follow from the link that the holder presents.
A t'LinkName' is a note for whoever manages the link later; it is no part of the grant and changes nothing about it.

'proposeChild' completes the request to the t'GrantSnapshot' of a child, whose lifetime ends at the deadline of the acting grant at the latest.
It checks nothing, so the operation policy has to decide about the proposed child before anyone stores it.

> Right lifetime = mkLifetime 7
> request = LinkRequest (Set.singleton ReadArticles) (LinkToArticle article) lifetime Nothing False Nothing
> decide instant chain (IssueChild (proposeChild instant acting identifier request))

An t'OpeningValue' belongs to one form that opens a one-time link, and the link’s new secret is derived from it.
-}
module Eselsohr.Link
    ( -- * Requests
      LinkRequest (..)
    , LinkScope (..)
    , Lifetime
    , LifetimeError (..)
    , mkLifetime
    , LinkName
    , LinkNameError (..)
    , mkLinkName
    , renderLinkName
    , AdditionLimit
    , AdditionLimitError (..)
    , mkAdditionLimit

      -- * Proposed grants
    , proposeChild

      -- * Values that open one-time links
    , OpeningValue (..)
    , OpeningValueError (..)
    , parseOpeningValue
    , renderOpeningValue
    ) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder (byteStringHex, toLazyByteString)
import Data.Char (digitToInt)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Time (UTCTime, addUTCTime, nominalDay)
import Eselsohr.Article (TitleError (..), mkTitle, renderTitle)
import Eselsohr.Capability (GrantSnapshot (..), OneTime (..), Permission (..), Permissions, Scope (..), maxAdditions, scopeCollection)
import Eselsohr.Id (ArticleId, CapabilityId)
import Numeric.Natural (Natural)

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

data LinkRequest = LinkRequest
    { requestedPermissions :: Permissions
    , requestedScope :: LinkScope
    , requestedLifetime :: Lifetime
    , requestedName :: Maybe LinkName
    , requestedOneTime :: Bool
    , requestedAdditions :: Maybe AdditionLimit
    -- ^ It has no effect without AddArticles.
    }
    deriving stock (Eq, Show)

data LinkScope = LinkToCollection | LinkToArticle ArticleId
    deriving stock (Eq, Show)

newtype Lifetime = Lifetime Integer
    deriving stock (Eq, Show)

data LifetimeError = InvalidLifetime
    deriving stock (Eq, Show)

-- | A lifetime of 1 to 36,500 days, so that the year of a deadline keeps four digits.
mkLifetime :: Integer -> Either LifetimeError Lifetime
mkLifetime days
    | days >= 1 && days <= 36500 = Right (Lifetime days)
    | otherwise = Left InvalidLifetime

newtype LinkName = LinkName Text
    deriving stock (Eq, Show)

data LinkNameError = EmptyLinkName | InvalidLinkName
    deriving stock (Eq, Show)

-- | A name of at most 100 characters, which is normalized and checked like the title of an article.
mkLinkName :: Text -> Either LinkNameError LinkName
mkLinkName input = case renderTitle <$> mkTitle input of
    Right name | Text.compareLength name 100 /= GT -> Right (LinkName name)
    Left EmptyTitle -> Left EmptyLinkName
    _ -> Left InvalidLinkName

renderLinkName :: LinkName -> Text
renderLinkName (LinkName name) = name

newtype AdditionLimit = AdditionLimit Natural
    deriving stock (Eq, Show)

data AdditionLimitError = InvalidAdditionLimit
    deriving stock (Eq, Show)

-- | A limit of 1 to 'maxAdditions' articles.
mkAdditionLimit :: Integer -> Either AdditionLimitError AdditionLimit
mkAdditionLimit count
    | count >= 1 && count <= toInteger maxAdditions = Right (AdditionLimit (fromInteger count))
    | otherwise = Left InvalidAdditionLimit

------------------------------------------------------------------------
-- Proposed grants
------------------------------------------------------------------------

-- | The identifier of the child has to be a fresh one.
proposeChild :: UTCTime -> GrantSnapshot -> CapabilityId -> LinkRequest -> GrantSnapshot
proposeChild instant acting identifier (LinkRequest permissions scope (Lifetime days) _ oneTime additions) =
    GrantSnapshot
        { grantId = identifier
        , grantParentId = Just (grantId acting)
        , grantScope = case scope of
            LinkToCollection -> WholeCollection collection
            LinkToArticle article -> OneArticle collection article
        , grantPermissions = permissions
        , grantExpiresAt = Just (maybe requestedEnd (min requestedEnd) (grantExpiresAt acting))
        , grantDepth = grantDepth acting + 1
        , grantOneTime = if oneTime then Just Unopened else Nothing
        , grantAdditionsLeft = if AddArticles `Set.member` permissions then limit <$> additions else Nothing
        }
  where
    collection = scopeCollection (grantScope acting)
    requestedEnd = addUTCTime (fromInteger days * nominalDay) instant
    limit (AdditionLimit count) = count

------------------------------------------------------------------------
-- Values that open one-time links
------------------------------------------------------------------------

{- | The bytes in a form that opens a one-time link, of which 'parseOpeningValue' accepts and an opening needs exactly 32.
They are all that someone who has the sent link lacks, so no instance shows them.
-}
newtype OpeningValue = OpeningValue {openingBytes :: ByteString}

data OpeningValueError = InvalidOpeningValue
    deriving stock (Eq, Show)

-- | It only accepts what 'renderOpeningValue' writes, lowercase hexadecimal digits.
parseOpeningValue :: Text -> Either OpeningValueError OpeningValue
parseOpeningValue input
    | Text.compareLength input 64 == EQ && Text.all (`elem` ['0' .. '9'] <> ['a' .. 'f']) input =
        Right . OpeningValue . ByteString.pack . map byte $ Text.chunksOf 2 input
    | otherwise = Left InvalidOpeningValue
  where
    byte = Text.foldl' (\value digit -> value * 16 + fromIntegral (digitToInt digit)) 0

renderOpeningValue :: OpeningValue -> Text
renderOpeningValue = decodeUtf8 . ByteString.toStrict . toLazyByteString . byteStringHex . openingBytes
