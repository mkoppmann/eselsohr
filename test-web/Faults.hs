{- |
Module      : Faults
Description : Damaged, locked, and overtaken collections

These functions change the file of a collection without the program, as a fault or another request would.
-}
module Faults
    ( damage
    , storeCorrupt
    , exhaustRevision
    , holdExclusive
    , holdWriteLock
    , heldAfterFirstTransaction
    , overtakenAt
    ) where

import Assertions (requireRight)
import Control.Monad (when)
import Data.IORef (atomicModifyIORef', newIORef)
import Database.SQLite.Simple (Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article (Article (..))
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.SQLite.Codec (toArticleBytes)
import Eselsohr.Store.SQLite.Open (collectionPath)
import Holders
import Paths (filePath)
import System.Directory (copyFile, doesFileExist, renameFile)

-- | Run a statement that may also break the constraints of the schema.
damage :: Holder -> SQL.Query -> IO ()
damage holder statement = withDatabase holder $ \connection ->
    mapM_ (SQL.execute_ connection) ["PRAGMA ignore_check_constraints = ON", statement]

-- | Store an article whose title is not canonical, so reading it is corruption.
storeCorrupt :: Holder -> Article -> IO ()
storeCorrupt holder corrupt = store holder [corrupt] >> update holder corrupt "UPDATE article SET title = ' Corrupt ' WHERE id = ?"

-- | Give an article its last possible revision.
exhaustRevision :: Holder -> Article -> IO ()
exhaustRevision holder edited = update holder edited "UPDATE article SET revision = 9223372036854775807 WHERE id = ?"

update :: Holder -> Article -> SQL.Query -> IO ()
update holder changed statement = do
    identifier <- requireRight (toArticleBytes (articleId changed))
    withDatabase holder $ \connection -> SQL.execute connection statement (Only identifier)

-- | Lock out readers and writers during an action.
holdExclusive :: Holder -> IO a -> IO a
holdExclusive = holdTransaction "BEGIN EXCLUSIVE"

-- | Lock out only writers during an action.
holdWriteLock :: Holder -> IO a -> IO a
holdWriteLock = holdTransaction "BEGIN IMMEDIATE"

holdTransaction :: SQL.Query -> Holder -> IO a -> IO a
holdTransaction begin holder action =
    SQL.withConnection (pathOf holder) $ \other -> do
        SQL.execute_ other begin
        result <- action
        SQL.execute_ other "ROLLBACK"
        pure result

{- | Run an action with the holder, whose collection becomes locked exclusively when the first transaction, which must be a read, samples the clock.
The read lock of this transaction rules out an exclusive lock on the same file, so a locked copy replaces the file.
-}
heldAfterFirstTransaction :: Holder -> (Holder -> IO a) -> IO a
heldAfterFirstTransaction holder action = do
    copyFile path locked
    SQL.withConnection locked $ \other -> do
        SQL.execute_ other "BEGIN EXCLUSIVE"
        action (holder `withClock` (replace >> hostClock (hostOf holder)))
  where
    path = pathOf holder
    locked = path <> ".locked"
    replace = doesFileExist locked >>= flip when (renameFile locked path)

{- | Run an action, and then one with the holder that begins with the state from before the first one.
The holder gets the state that the first one left when the transaction with this number samples the clock, which therefore still works on the previous file.
-}
overtakenAt :: Int -> Holder -> IO a -> (Holder -> IO b) -> IO (a, b)
overtakenAt number holder first' second' = do
    copyFile path before
    result <- first'
    renameFile path after
    renameFile before path

    samples <- newIORef 1
    let clock = do
            sample <- atomicModifyIORef' samples (\n -> (n + 1, n))
            when (sample == number) (renameFile after path)
            hostClock (hostOf holder)
    (result,) <$> second' (holder `withClock` clock)
  where
    path = pathOf holder
    before = path <> ".before"
    after = path <> ".after"

pathOf :: Holder -> FilePath
pathOf holder = filePath (collectionPath (hostDirectory (hostOf holder)) (collectionOf holder))
