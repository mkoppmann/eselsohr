{- |
Module      : Database
Description : What only tests do with a database

The tests also create files, which "Eselsohr.SQLite" never does, and see the statements that other code runs.
-}
module Database
    ( withConnection
    , withTransaction
    , withImmediateTransaction
    , withExclusiveTransaction
    , withSavepoint
    , writeEarly
    , withTrace
    , statement
    ) where

import Control.Concurrent.MVar (withMVar)
import Control.Exception (bracket, bracket_, mask, onException, uninterruptibleMask_)
import Control.Monad (unless)
import Data.ByteString qualified as ByteString
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Eselsohr.SQLite (Statement, close, execute_, openFile)
import Eselsohr.SQLite.Foreign (Connection (..), Database, Prepared)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..), CUInt (..))
import Foreign.Ptr (FunPtr, Ptr, freeHaskellFunPtr, nullFunPtr, nullPtr)
import System.Directory (doesFileExist)

------------------------------------------------------------------------
-- Connections
------------------------------------------------------------------------

-- | Open a file, and create it first if it is missing.
withConnection :: FilePath -> (Connection -> IO a) -> IO a
withConnection path = bracket open close
  where
    -- To close a file ends all locks that this process has on it, so an existing one stays untouched.
    open = doesFileExist path >>= (`unless` writeFile path "") >> openFile (encodeUtf8 (Text.pack path))

------------------------------------------------------------------------
-- Transactions
------------------------------------------------------------------------

withTransaction, withImmediateTransaction, withExclusiveTransaction, withSavepoint :: Connection -> IO a -> IO a
withTransaction = between "BEGIN" "COMMIT" "ROLLBACK"
withImmediateTransaction = between "BEGIN IMMEDIATE" "COMMIT" "ROLLBACK"
withExclusiveTransaction = between "BEGIN EXCLUSIVE" "COMMIT" "ROLLBACK"
withSavepoint = between "SAVEPOINT test" "RELEASE test" "ROLLBACK TO test"

-- | Write the changes of the current transaction to the file before the commit, as SQLite does it when they need too much memory.
writeEarly :: Connection -> IO ()
writeEarly (Connection variable) = withMVar variable . mapM_ $ \database -> do
    code <- writeCache database
    unless (code == 0) (fail ("SQLite wrote nothing: " <> show code))

foreign import ccall "sqlite3_db_cacheflush" writeCache :: Ptr Database -> IO CInt

between :: Statement -> Statement -> Statement -> Connection -> IO a -> IO a
between begin commit rollback connection action = mask $ \restore -> do
    execute_ connection begin
    result <- restore action `onException` execute_ connection rollback
    result <$ execute_ connection commit

------------------------------------------------------------------------
-- Statements of other code
------------------------------------------------------------------------

-- | A statement that a test puts together.
statement :: Text -> Statement
statement = fromString . Text.unpack

-- | Pass each statement that begins during an action to a callback, with the values of its parameters, also those that SQLite runs inside of others.
withTrace :: Connection -> (Text -> IO ()) -> IO a -> IO a
withTrace (Connection variable) see action =
    bracket (traceCallback report) freeHaskellFunPtr $ \callback ->
        bracket_ (install beginning callback) (uninterruptibleMask_ (install 0 nullFunPtr)) action
  where
    install events callback = withMVar variable (mapM_ (\database -> traceStatements database events callback nullPtr))
    beginning = 1 -- SQLITE_TRACE_STMT
    report _ _ prepared text = do
        unexpanded <- ByteString.packCString text
        if "--" `ByteString.isPrefixOf` unexpanded
            then see (decodeUtf8Lenient unexpanded)
            else bracket (expandedText prepared) freeText ByteString.packCString >>= see . decodeUtf8Lenient
        pure 0

type Report = CUInt -> Ptr () -> Ptr Prepared -> CString -> IO CInt

foreign import ccall "wrapper" traceCallback :: Report -> IO (FunPtr Report)
foreign import ccall "sqlite3_trace_v2" traceStatements :: Ptr Database -> CUInt -> FunPtr Report -> Ptr () -> IO CInt
foreign import ccall "sqlite3_expanded_sql" expandedText :: Ptr Prepared -> IO CString
foreign import ccall "sqlite3_free" freeText :: CString -> IO ()
