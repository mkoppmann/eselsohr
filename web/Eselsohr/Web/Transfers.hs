{- |
Module      : Eselsohr.Web.Transfers
Description : The limit of imports and exports at the same time

An import and an export can need a few hundred megabytes, and free them only once their response has been sent.
So at most two of them run at the same time, and one for each collection, because the links of one could otherwise keep all others from importing.
Pages and other forms need no place, so they never wait for one.

> transfers <- newTransfers 5000000 60000000
> withPlace transfers nextChunk $ \takePlace -> takePlace collection >>= maybe refuse receive
-}
module Eselsohr.Web.Transfers
    ( Transfers
    , newTransfers
    , withPlace
    ) where

import Control.Exception (finally)
import Data.ByteString (ByteString)
import Data.Foldable (fold)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word64)
import Eselsohr.Id (CollectionId)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (TVar, atomically, newTVarIO, readTVar, retry, writeTVar)
import System.Timeout (timeout)

data Transfers = Transfers
    { longestWait :: Int
    , longestArrival :: Word64
    , running :: TVar (Set CollectionId)
    }

-- | How many microseconds a request waits for a place, and how many its file can take to arrive after that.
newTransfers :: Int -> Word64 -> IO Transfers
newTransfers wait arrival = Transfers wait arrival <$> newTVarIO Set.empty

{- | Run an action that can take a place for one collection, which is free again when this action has ended.
If no place becomes free in time, it gets 'Nothing', and otherwise the given one that reads the next part of a file, but which returns nothing once the time for the file is over.
-}
withPlace :: Transfers -> IO ByteString -> ((CollectionId -> IO (Maybe (IO ByteString))) -> IO a) -> IO a
withPlace transfers nextChunk use = do
    -- The transaction that takes the place also stores it here, so a timeout or cancellation right after it loses nothing.
    held <- newTVarIO Set.empty
    let takePlace collection = timeout (longestWait transfers) $ do
            atomically $ do
                others <- readTVar (running transfers)
                if Set.size others < 2 && collection `Set.notMember` others
                    then writeTVar (running transfers) (Set.insert collection others) >> writeTVar held (Set.singleton collection)
                    else retry
            nextUntil . (+ longestArrival transfers * 1000) <$> getMonotonicTimeNSec
        giveBack = do
            own <- readTVar held
            others <- readTVar (running transfers)
            writeTVar (running transfers) (others `Set.difference` own)
    use takePlace `finally` atomically giveBack
  where
    nextUntil end = do
        now <- getMonotonicTimeNSec
        if now < end then fold <$> timeout (fromIntegral ((end - now) `div` 1000)) nextChunk else pure ""
