{- |
Module      : Eselsohr.Store.Runtime.Host
Description : The authority of the host that the Store runs with

A t'CollectionHost' combines the opened collections directory with the clock that decides about expiration and dates new articles.
Every operation samples this clock inside its transaction, so a clock that blocks holds up the collection, and a wrong one revives expired grants.
Only the executable and tests construct a host.
"Eselsohr.Store.Runtime" exports the type without its constructor, for code that serves a host and must not name another directory or clock.

> CollectionHost directory getCurrentTime
-}
module Eselsohr.Store.Runtime.Host (CollectionHost (..)) where

import Data.Time (UTCTime)
import Eselsohr.Store.SQLite.Open (CollectionDirectory)

data CollectionHost = CollectionHost
    { hostDirectory :: CollectionDirectory
    , hostClock :: IO UTCTime
    }
