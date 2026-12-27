{- |
Module      : Eselsohr.Store.SQLite.Holder
Description : What a protected operation gets about the holder of a link
-}
module Eselsohr.Store.SQLite.Holder (Holder (..)) where

import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection)
import Eselsohr.Store.SQLite.Bearer (Bearer)

-- | A presented bearer, the opened file of its collection, and the clock that tells whether its grant has expired.
data Holder = Holder
    { holderConnection :: Connection
    , holderBearer :: Bearer
    , holderClock :: IO UTCTime
    }
