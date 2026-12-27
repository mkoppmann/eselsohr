{- |
Module      : Eselsohr.Store.SQLite.Internal.Random
Description : Identifiers and bearers from a random generator

The generator has to return as many bytes as it is asked for, and each function fails with an 'IOException' if it doesn’t.
-}
module Eselsohr.Store.SQLite.Internal.Random
    ( randomId
    , randomBearer
    ) where

import Data.Bits ((.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.SQLite.Bearer (Bearer, newBearer)
import Eselsohr.Store.SQLite.Codec (CodecError)

-- | Draw a UUIDv4, and pass its bytes to one of the functions for identifiers in "Eselsohr.Store.SQLite.Codec".
randomId :: (ByteString -> Either CodecError a) -> (Int -> IO ByteString) -> IO a
randomId fromBytes randomBytes = randomBytes 16 >>= either (const wrongLength) pure . fromBytes . ByteString.pack . zipWith mark [0 :: Int ..] . ByteString.unpack
  where
    mark 6 byte = (byte .&. 0x0f) .|. 0x40
    mark 8 byte = (byte .&. 0x3f) .|. 0x80
    mark _ byte = byte

randomBearer :: CollectionId -> (Int -> IO ByteString) -> IO Bearer
randomBearer collection randomBytes = randomBytes 32 >>= maybe wrongLength pure . newBearer collection

wrongLength :: IO a
wrongLength = ioError (userError "The random generator returned a wrong number of bytes.")
