{- |
Module      : Eselsohr.Store.Runtime.Host
Description : The authority of the host that the Store runs with

A t'CollectionHost' is the authority that the Store runs with, so only the executable and tests construct one.
"Eselsohr.Store.Runtime" exports the type without its constructor, for code that serves a host and must not name another directory, clock, generator, quota, or order.

Every transaction samples the clock, where additions and new links also draw from the generator, so a clock that blocks holds up the collection, and a wrong one revives expired grants.
Whoever can predict the generator knows the secrets of all links that are issued, and can compute those that a sent one-time link gets, so the executable passes the one of the operating system.
It has to return as many bytes as it is asked for.

> CollectionHost directory inPlace getCurrentTime getEntropy 5000 turns
-}
module Eselsohr.Store.Runtime.Host (CollectionHost (..)) where

import Data.ByteString (ByteString)
import Data.Time (UTCTime)
import Eselsohr.Store.Runtime.Turns (Turns)
import Eselsohr.Store.SQLite.Open (CollectionDirectory)
import Numeric.Natural (Natural)

data CollectionHost = CollectionHost
    { hostDirectory :: CollectionDirectory
    , hostInPlace :: IO Bool
    -- ^ The action of 'Eselsohr.Store.SQLite.Lock.holdSharedLock', which only runs if the file of a collection is missing.
    , hostClock :: IO UTCTime
    , hostRandomBytes :: Int -> IO ByteString
    , hostQuota :: Natural
    -- ^ The number of articles at which a collection is full.
    , hostTurns :: Turns
    }
