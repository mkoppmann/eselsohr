{- |
Module      : Eselsohr.Store.Runtime.Turns
Description : The order of the operations on each collection

SQLite lets one writer at a time change a collection and has no order for those who wait, so many requests of one link could keep the ones of another link waiting until they fail.
With t'Turns', the operations on one collection run one after another in the order in which they get a place, while those on different collections run at the same time.

Each bearer has only one place, because the operations of its holder can’t run at the same time anyway, and more places would only delay the other holders.
Its next operation gets the place when the previous one has ended, and 'inTurn' returns 'Nothing' if this takes longer than the time that 'newTurns' receives, in microseconds.
With a place, an operation waits for at most one operation of each other bearer that arrived before it, so this wait needs no limit.
Nobody has checked the bearer yet, so an unknown one gets a place of its own, but it takes none of another bearer and holds it only until the collection denies it.

A place and the turn are both an 'MVar', which wakes its waiting threads in the order in which they arrived.
They only exist while somebody holds or waits for them, and 'idle' tells tests whether this is still the case.
Other processes don’t take part in this order.

> turns <- newTurns 5000000
> inTurn turns bearer (withExistingCollection directory (bearerCollection bearer) use)
-}
module Eselsohr.Store.Runtime.Turns
    ( Turns
    , newTurns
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
    { longestWait :: Int
    , places :: Locks ByteString
    , orders :: Locks CollectionId
    }

newTurns :: Int -> IO Turns
newTurns microseconds = Turns microseconds <$> newLocks <*> newLocks

-- | Run an operation on the collection of the bearer when its turn comes, or return 'Nothing' if the bearer has no free place in time.
inTurn :: Turns -> Bearer -> IO a -> IO (Maybe a)
inTurn turns bearer operation =
    withLockOf (places turns) (bearerHash bearer) $ \place ->
        bracket (timeout (longestWait turns) (takeMVar place)) (mapM_ (putMVar place)) $ \case
            Nothing -> pure Nothing
            Just () -> withLockOf (orders turns) (bearerCollection bearer) $ \order ->
                Just <$> withMVar order (const operation)

-- | Whether nobody holds or waits for a place or a turn.
idle :: Turns -> IO Bool
idle turns = (&&) <$> unused (places turns) <*> unused (orders turns)

------------------------------------------------------------------------
-- Locks
------------------------------------------------------------------------

-- | A lock for each key that somebody holds or waits for.
newtype Locks key = Locks (IORef (Map key Lock))

data Lock = Lock
    { users :: !Int
    , lock :: !(MVar ())
    }

newLocks :: IO (Locks key)
newLocks = Locks <$> newIORef Map.empty

unused :: Locks key -> IO Bool
unused (Locks locks) = Map.null <$> readIORef locks

-- | Run an action with the lock of the key, which is the same one for everybody until the last action has ended.
withLockOf :: (Ord key) => Locks key -> key -> (MVar () -> IO a) -> IO a
withLockOf (Locks locks) key = bracket enter (const leave)
  where
    enter = do
        new <- newMVar ()
        atomicModifyIORef' locks $ \current ->
            let entered = maybe (Lock 1 new) (\found -> found{users = users found + 1}) (Map.lookup key current)
             in (Map.insert key entered current, lock entered)
    leave = atomicModifyIORef' locks $ \current -> (Map.update left key current, ())
    left found
        | users found == 1 = Nothing
        | otherwise = Just found{users = users found - 1}
