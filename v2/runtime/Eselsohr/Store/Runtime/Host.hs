{- |
Module      : Eselsohr.Store.Runtime.Host
Description : The authority of the host that the Store runs with

A t'CollectionHost' combines the opened collections directory with the clock that decides about expiration, dates new articles, and sets the deadlines of new links, with the random generator for the identifiers of articles and links and for the secrets of links, with the quota, the number of articles at which a collection is full and accepts no more, and with the t'Turns' that all requests share.
'hostInPlace' tells whether the path of the directory still leads to it, comes from 'Eselsohr.Store.SQLite.Lock.holdSharedLock', and only runs if the file of a collection is missing.
Every operation samples this clock inside its transaction, so a clock that blocks holds up the collection, and a wrong one revives expired grants.
The generator returns as many bytes as it is asked for, and an operation draws from it inside its transaction too.
Whoever can predict it knows the secrets of all links that are issued, so the executable passes the one of the operating system.
Only the executable and tests construct a host.
"Eselsohr.Store.Runtime" exports the type without its constructor, for code that serves a host and must not name another directory, clock, generator, quota, or order.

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
    , hostClock :: IO UTCTime
    , hostRandomBytes :: Int -> IO ByteString
    , hostQuota :: Natural
    , hostTurns :: Turns
    }
