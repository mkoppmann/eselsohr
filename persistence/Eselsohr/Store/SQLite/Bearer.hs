{- |
Module      : Eselsohr.Store.SQLite.Bearer
Description : Bearer token parsing

A t'Bearer' is a canonical token in the format @v2.\<collection\>.\<secret\>@, of whose secret storage keeps only the hash.
-}
module Eselsohr.Store.SQLite.Bearer
    ( Bearer
    , BearerError (..)
    , parseBearer
    , newBearer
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
import Eselsohr.Store.SQLite.Codec (fromCollectionBytes, toCollectionBytes)

data Bearer = Bearer Text CollectionId !ByteString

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
            pure (Bearer input collection (tokenHash collectionBytes secret))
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
    pure (Bearer token collection (tokenHash collectionBytes secret))
  where
    encode = decodeUtf8 . Base64.encodeUnpadded

renderBearer :: Bearer -> Text
renderBearer (Bearer original _ _) = original

bearerCollection :: Bearer -> CollectionId
bearerCollection (Bearer _ collection _) = collection

-- | What storage keeps in place of the secret.
bearerHash :: Bearer -> ByteString
bearerHash (Bearer _ _ digest) = digest

-- | The input is fixed, since a change would invalidate every link, and binds the secret to its collection.
tokenHash :: ByteString -> ByteString -> ByteString
tokenHash collectionBytes secret = SHA256.hash ("eselsohr:bearer:v2\0" <> collectionBytes <> secret)
