{- |
Module      : Eselsohr.Store.Runtime.Turns
Description : The order of the operations on each collection

SQLite has no order for those who wait to change a collection, so many requests of one link could keep the ones of another link waiting until they fail.
With t'Turns', the operations on one collection run one after another in the order in which they get a place, while those on different collections run at the same time.

Each bearer has only one place, because the operations of its holder can’t run at the same time anyway, and more places would only delay the other holders.
Its next operation gets the place when the previous one has ended, and 'inTurn' returns 'Nothing' if this takes too long.
With a place, an operation waits for at most one operation of each other bearer that arrived before it, so this wait needs no limit.
Nobody has checked the bearer yet, so an unknown one gets a place of its own, but it takes none of another bearer and holds it only until the collection denies it.

A waiting request keeps its connection to the server, which the requests to other collections need too, so the 'First' operation of a request doesn’t wait if there are already too many.
Those with the same bearer count twice, so the more bearers take part, the fewer operations each of them can have.
Up to four always wait, because many unknown bearers could otherwise turn away the requests of a holder.
A 'Further' operation always waits too, because refusing it would waste what the request has already done.

An 'MVar' wakes its waiting threads in the order in which they arrived.
Other processes don’t take part in this order.

> turns <- newTurns 100 5000000
> inTurn turns First bearer (withExistingCollection directory (bearerCollection bearer) use)
-}
module Eselsohr.Store.Runtime.Turns
    ( Turns
    , newTurns
    , Step (..)
    , inTurn
    , idle
    ) where

import Control.Concurrent.MVar (MVar, newMVar, putMVar, takeMVar, withMVar)
import Control.Exception (bracket)
import Data.ByteString (ByteString)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, bearerHash)
import System.Timeout (timeout)

data Turns = Turns
    { mostOthers :: Int
    , longestWait :: Int
    , places :: Locks ByteString
    , orders :: Locks CollectionId
    }

-- | How many other operations keep a new request from waiting, counted as described above, and how many microseconds an operation waits for its place.
newTurns :: Int -> Int -> IO Turns
newTurns others microseconds = Turns others microseconds <$> newLocks <*> newLocks

-- | The position of an operation in its request.
data Step = First | Further

-- | Run an operation on the collection of the bearer when its turn comes, or return 'Nothing' if there are too many others or the bearer has no free place in time.
inTurn :: Turns -> Step -> Bearer -> IO a -> IO (Maybe a)
inTurn turns step bearer operation =
    withLockOf (orders turns) (bearerCollection bearer) $ \others order ->
        withLockOf (places turns) (bearerHash bearer) $ \own place ->
            if tooMany own others
                then pure Nothing
                else holding (longestWait turns) place (withMVar order (const operation))
  where
    tooMany own others = case step of
        First -> own >= 4 && own + others >= mostOthers turns
        Further -> False

-- | Run an action with the lock, or return 'Nothing' if the lock isn’t free within these microseconds.
holding :: Int -> MVar () -> IO a -> IO (Maybe a)
holding microseconds place action = bracket (timeout microseconds (takeMVar place)) (mapM_ (putMVar place)) (traverse (const action))

-- | Whether nobody holds or waits for a place or a turn.
idle :: Turns -> IO Bool
idle turns = (&&) <$> unused (places turns) <*> unused (orders turns)

------------------------------------------------------------------------
-- Locks
------------------------------------------------------------------------

newtype Locks key = Locks (IORef (Map key Lock))

data Lock = Lock
    { users :: !Int
    , lock :: !(MVar ())
    }

newLocks :: IO (Locks key)
newLocks = Locks <$> newIORef Map.empty

unused :: Locks key -> IO Bool
unused (Locks locks) = Map.null <$> readIORef locks

-- | Pass on the number of others that have the lock of the key, and this lock, which is the same one for everybody until the last action has ended.
withLockOf :: (Ord key) => Locks key -> key -> (Int -> MVar () -> IO a) -> IO a
withLockOf (Locks locks) key use = bracket enter (const leave) $ \found -> use (users found) (lock found)
  where
    enter = do
        new <- newMVar ()
        atomicModifyIORef' locks $ \current ->
            let found = Map.findWithDefault (Lock 0 new) key current
             in (Map.insert key found{users = users found + 1} current, found)
    leave = atomicModifyIORef' locks $ \current -> (Map.update left key current, ())
    left found
        | users found == 1 = Nothing
        | otherwise = Just found{users = users found - 1}
