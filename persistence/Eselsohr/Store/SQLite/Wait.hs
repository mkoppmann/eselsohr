{- |
Module      : Eselsohr.Store.SQLite.Wait
Description : Waiting for a collection that another connection blocks

SQLite would sleep in a foreign call, which occupies an operating system thread and can’t be cancelled, so 'whileBlocked' waits in Haskell.
-}
module Eselsohr.Store.SQLite.Wait
    ( Wait (..)
    , whileBlocked
    , requestWait
    , commandWait
    ) where

import Control.Concurrent (threadDelay)
import GHC.Clock (getMonotonicTime)

data Wait = Wait
    { waitSeconds :: Double
    , longestPause :: Int
    -- ^ In microseconds. The pauses start with one millisecond and grow up to this one.
    }

{- | Repeat an action while its result says that another connection blocks it, and return the last result once the wait is over.
The time is measured instead of adding up the pauses, which last longer on a busy processor.
Cancellation interrupts the pauses even under 'mask'.
-}
whileBlocked :: Wait -> (a -> Bool) -> IO a -> IO a
whileBlocked wait blocked action = do
    start <- getMonotonicTime
    let go pause = do
            result <- action
            now <- getMonotonicTime
            if blocked result && now - start < waitSeconds wait
                then threadDelay pause >> go (min (longestPause wait) (2 * pause))
                else pure result
    go 1000

-- | Somebody waits for the page, so this is short, but with long pauses, so that many waiting threads don’t keep the processor busy themselves.
requestWait :: Wait
requestWait = Wait{waitSeconds = 0.5, longestPause = 50000}

{- | A missing backup is worse than a late one, so this is longer than the wait of a request.
The pauses stay short, because writes that follow each other closely leave the collection free only for a few milliseconds.
-}
commandWait :: Wait
commandWait = Wait{waitSeconds = 10, longestPause = 1000}
