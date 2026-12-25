{- |
Module      : Eselsohr.Store.Runtime.Host
Description : The authority of the host that the Store runs with

A t'CollectionHost' combines the opened collections directory with the clock that decides about expiration and dates new articles, with the random generator for their identifiers, and with the quota, the number of articles at which a collection is full and accepts no more.
Every operation samples this clock inside its transaction, so a clock that blocks holds up the collection, and a wrong one revives expired grants.
The generator returns as many bytes as it is asked for, and an addition draws from it inside its transaction too.
Only the executable and tests construct a host.
"Eselsohr.Store.Runtime" exports the type without its constructor, for code that serves a host and must not name another directory, clock, generator, or quota.

> CollectionHost directory getCurrentTime getRandomBytes 5000
-}
module Eselsohr.Store.Runtime.Host (CollectionHost (..)) where

import Data.ByteString (ByteString)
import Data.Time (UTCTime)
import Eselsohr.Store.SQLite.Open (CollectionDirectory)
import Numeric.Natural (Natural)

data CollectionHost = CollectionHost
    { hostDirectory :: CollectionDirectory
    , hostClock :: IO UTCTime
    , hostRandomBytes :: Int -> IO ByteString
    , hostQuota :: Natural
    }
