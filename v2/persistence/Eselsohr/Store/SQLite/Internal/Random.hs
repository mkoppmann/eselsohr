{- |
Module      : Eselsohr.Store.SQLite.Internal.Random
Description : UUIDv4 bytes from a random generator

The generator has to return as many bytes as it is asked for.
-}
module Eselsohr.Store.SQLite.Internal.Random
    ( randomUuidBytes
    ) where

import Data.Bits ((.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString

randomUuidBytes :: (Int -> IO ByteString) -> IO ByteString
randomUuidBytes randomBytes = do
    bytes <- randomBytes 16
    pure . ByteString.pack . zipWith mark [0 :: Int ..] $ ByteString.unpack bytes
  where
    mark 6 byte = (byte .&. 0x0f) .|. 0x40
    mark 8 byte = (byte .&. 0x3f) .|. 0x80
    mark _ byte = byte
