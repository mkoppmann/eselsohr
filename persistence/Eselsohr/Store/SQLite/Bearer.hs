{- |
Module      : Eselsohr.Store.SQLite.Bearer
Description : Bearer tokens and their secrets

A t'Bearer' is a canonical token in the format @v2.\<collection\>.\<secret\>@, of whose secret storage keeps only the hash.
When a one-time link is opened, it gets the one that 'openedBearer' derives, which nobody can choose, or compute without both the previous one and the value.
-}
module Eselsohr.Store.SQLite.Bearer
    ( Bearer
    , BearerError (..)
    , parseBearer
    , newBearer
    , openedBearer
    , renderBearer
    , bearerCollection
    , bearerHash
    ) where

import Control.Monad (unless)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Base64.URL qualified as Base64
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Eselsohr.Id (CollectionId)
import Eselsohr.Link (OpeningValue (..))
import Eselsohr.Store.SQLite.Codec (fromCollectionBytes, toCollectionBytes)

-- | The token, its two parts, and the hash.
data Bearer = Bearer Text CollectionId ByteString !ByteString

data BearerError = InvalidBearer
    deriving stock (Eq, Show)

parseBearer :: Text -> Either BearerError Bearer
parseBearer input
    | Text.compareLength input 69 /= EQ = Left InvalidBearer
    | otherwise = case Text.splitOn "." input of
        ["v2", collectionText, secretText] -> do
            collectionBytes <- decodeField 22 16 collectionText
            collection <- first (const InvalidBearer) $ fromCollectionBytes collectionBytes
            secret <- decodeField 43 32 secretText
            pure (Bearer input collection secret (tokenHash collectionBytes secret))
        _ -> Left InvalidBearer
  where
    decodeField encodedLength decodedLength encoded = do
        unless (Text.length encoded == encodedLength) (Left InvalidBearer)
        let bytes = encodeUtf8 encoded
        decoded <- first (const InvalidBearer) $ Base64.decodeUnpadded bytes
        unless (ByteString.length decoded == decodedLength && Base64.encodeUnpadded decoded == bytes) (Left InvalidBearer)
        pure decoded

-- | The secret must have exactly 32 bytes.
newBearer :: CollectionId -> ByteString -> Either BearerError Bearer
newBearer collection secret = do
    unless (ByteString.length secret == 32) (Left InvalidBearer)
    collectionBytes <- first (const InvalidBearer) (toCollectionBytes collection)
    let token = "v2." <> encode collectionBytes <> "." <> encode secret
    pure (Bearer token collection secret (tokenHash collectionBytes secret))
  where
    encode = decodeUtf8 . Base64.encodeUnpadded

{- | The bearer that replaces this one when its link is opened with this value.
The same value leads to the same bearer again.
-}
openedBearer :: Bearer -> OpeningValue -> Either BearerError Bearer
openedBearer (Bearer _ collection secret _) (OpeningValue value) = do
    unless (ByteString.length value == 32) (Left InvalidBearer)
    collectionBytes <- first (const InvalidBearer) (toCollectionBytes collection)
    newBearer collection (SHA256.hmac secret ("eselsohr:opening:v2\0" <> collectionBytes <> value))

renderBearer :: Bearer -> Text
renderBearer (Bearer original _ _ _) = original

bearerCollection :: Bearer -> CollectionId
bearerCollection (Bearer _ collection _ _) = collection

-- | What storage keeps in place of the secret.
bearerHash :: Bearer -> ByteString
bearerHash (Bearer _ _ _ digest) = digest

-- | The input is fixed, since a change would invalidate every link, and binds the secret to its collection.
tokenHash :: ByteString -> ByteString -> ByteString
tokenHash collectionBytes secret = SHA256.hash ("eselsohr:bearer:v2\0" <> collectionBytes <> secret)
