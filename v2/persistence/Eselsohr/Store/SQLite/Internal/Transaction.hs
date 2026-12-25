{- |
Module      : Eselsohr.Store.SQLite.Internal.Transaction
Description : Read and write transaction actions and runners

t'ReadTx' and t'WriteTx' sequence SQLite actions using a fixed connection, bearer, and trusted clock.
Their types distinguish read actions from write actions and bind each action to the transaction in which it can run.

'runReadTransaction' opens a deferred transaction; 'runWriteTransaction' opens an immediate transaction with the required durability settings.
'runOperatorTransaction' writes in the same way for a command of the operator, which nothing authorizes.
All runners check connection settings, commit successful results, and roll back failures while preserving unexpected exceptions.
If another connection blocks the start or the commit, they wait for it with 'whileBlocked' before they fail with 'StoreBusy'.
If the commit fails for another reason, the result is 'StoreUnconfirmed', because the change can be stored nevertheless.
The action runs once, after the wait for the start, so its queries and its clock see the state that the other connection left behind.
A write holds its locks while its commit waits, which keeps out other writes and new reads, so only the reads in progress delay it.
The caller must use the connection exclusively and leave its opening callback on failure so the connection closes.
-}
module Eselsohr.Store.SQLite.Internal.Transaction
    ( -- * Transaction types
      StoreError (..)
    , Tx
    , ReadTx
    , WriteTx
    , TxContext (..)

      -- * Running transactions
    , runReadTransaction
    , runWriteTransaction
    , runOperatorTransaction

      -- * Transaction actions
    , askContext
    , liftTxIO
    , checked
    , decoded
    ) where

import Control.Exception (SomeException, catch, mask, throwIO, try)
import Control.Monad (ap, join, unless, void)
import Data.Bifunctor (first)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection (..), Only (..))
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3 qualified as SQLite
import Database.SQLite3.Direct qualified as Direct
import Eselsohr.Store.SQLite.Bearer (Bearer)
import Eselsohr.Store.SQLite.Codec (CodecError, catchConversionErrors)
import Eselsohr.Store.SQLite.Open (Wait, requestWait, whileBlocked)

------------------------------------------------------------------------
-- Transaction types
------------------------------------------------------------------------

data StoreError
    = StoreDenied
    | StoreBusy
    | StoreCorrupt
    | StoreFault
    | -- | The commit failed, but the change can be stored.
      StoreUnconfirmed
    | StoreTransactionActive
    | StoreNotFound
    | StoreInvalidRevision
    | StoreConflict
    | StoreRevisionExhausted
    deriving stock (Eq, Show)

data TxContext = TxContext Connection Bearer (IO UTCTime)

data TxMode = ReadMode | WriteMode

type role Tx nominal nominal representational
newtype Tx (mode :: TxMode) tx a = Tx (TxContext -> IO (Either StoreError a))

type ReadTx tx = Tx ReadMode tx
type WriteTx tx = Tx WriteMode tx

instance Functor (Tx mode tx) where
    fmap f (Tx action) = Tx (fmap (fmap f) . action)

instance Applicative (Tx mode tx) where
    pure value = Tx (\_ -> pure (Right value))
    (<*>) = ap

instance Monad (Tx mode tx) where
    Tx action >>= next = Tx $ \context -> do
        result <- action context
        case result of
            Left err -> pure (Left err)
            Right value -> case next value of
                Tx following -> following context

------------------------------------------------------------------------
-- Running transactions
------------------------------------------------------------------------

{- | Run the action in a DEFERRED transaction, committing on success and rolling back on failure.
The connection, bearer, and trusted clock are fixed for the transaction.
The caller must use the connection exclusively and leave its opening callback on failure so the connection closes.
-}
runReadTransaction :: Connection -> Bearer -> IO UTCTime -> (forall tx. ReadTx tx a) -> IO (Either StoreError a)
runReadTransaction = runPresented ReadMode

-- | Run the action in an IMMEDIATE transaction with the same cleanup and caller requirements as runReadTransaction.
runWriteTransaction :: Connection -> Bearer -> IO UTCTime -> (forall tx. WriteTx tx a) -> IO (Either StoreError a)
runWriteTransaction = runPresented WriteMode

{- | Run an action without authorization, with the same settings, cleanup, and caller requirements.
Only its start waits this long, because a waiting commit keeps out new reads.
-}
runOperatorTransaction :: Wait -> Connection -> IO (Either StoreError a) -> IO (Either StoreError a)
runOperatorTransaction = runTransaction WriteMode

runPresented :: TxMode -> Connection -> Bearer -> IO UTCTime -> (forall tx. Tx mode tx a) -> IO (Either StoreError a)
runPresented mode connection bearer clock action = case action of
    Tx perform -> runTransaction mode requestWait connection (perform (TxContext connection bearer clock))

runTransaction :: TxMode -> Wait -> Connection -> IO (Either StoreError a) -> IO (Either StoreError a)
runTransaction mode wait connection action = mask $ \restore -> do
    begun <- beginTransaction mode wait connection
    case begun of
        Left err -> pure (Left err)
        Right () -> do
            outcome <- try @SomeException $ do
                result <- restore . fmap join . storeCheck $ runBody mode connection action
                commitOnSuccess connection result

            finishTransaction connection outcome

beginTransaction :: TxMode -> Wait -> Connection -> IO (Either StoreError ())
beginTransaction mode wait connection = do
    ready <- join <$> waitCheck wait (checkReady mode connection)
    case ready of
        Left err -> pure (Left err)
        Right () -> do
            let begin = case mode of
                    ReadMode -> "BEGIN DEFERRED"
                    WriteMode -> "BEGIN IMMEDIATE"
            waitCheck wait (SQL.execute_ connection begin)

runBody :: TxMode -> Connection -> IO (Either StoreError a) -> IO (Either StoreError a)
runBody mode connection action = do
    settings <- join <$> waitCheck requestWait (lockForReading connection >> checkSettings mode connection)
    case settings of
        Left err -> pure (Left err)
        Right () -> action

-- | Take the read lock before the action, because a DEFERRED transaction takes it only in its first query.
lockForReading :: Connection -> IO ()
lockForReading connection = void (SQL.query_ connection "PRAGMA main.schema_version" :: IO [Only Int64])

commitOnSuccess :: Connection -> Either StoreError a -> IO (Either StoreError a)
commitOnSuccess _ (Left err) = pure (Left err)
commitOnSuccess connection (Right value) = do
    committed <- waitCheck requestWait (SQL.execute_ connection "COMMIT")
    pure $ case committed of
        Right () -> Right value
        Left StoreBusy -> Left StoreBusy
        Left _ -> Left StoreUnconfirmed

finishTransaction :: Connection -> Either SomeException (Either StoreError a) -> IO (Either StoreError a)
finishTransaction _ (Right (Right value)) = pure (Right value)
finishTransaction connection outcome = do
    rolledBack <- rollbackIfActive connection
    case outcome of
        Left exception -> throwIO exception
        Right result -> pure (either (const (Left StoreFault)) (const result) rolledBack)

rollbackIfActive :: Connection -> IO (Either StoreError ())
rollbackIfActive connection = storeCheck $ do
    autocommit <- Direct.getAutoCommit (connectionHandle connection)
    unless autocommit (SQL.execute_ connection "ROLLBACK")

checkReady :: TxMode -> Connection -> IO (Either StoreError ())
checkReady mode connection = do
    autocommit <- Direct.getAutoCommit (connectionHandle connection)
    if not autocommit
        then pure (Left StoreTransactionActive)
        else do
            settings <- checkSettings mode connection
            case (settings, mode) of
                (Right (), WriteMode) -> configureWrite connection
                _ -> pure settings

configureWrite :: Connection -> IO (Either StoreError ())
configureWrite connection = do
    SQL.execute_ connection "PRAGMA main.synchronous = EXTRA"
    SQL.execute_ connection "PRAGMA main.secure_delete = ON"

    synchronous <- SQL.query_ connection "PRAGMA main.synchronous"
    secureDelete <- SQL.query_ connection "PRAGMA main.secure_delete"
    pure (validateWriteSettings synchronous secureDelete)

validateWriteSettings :: [Only Int64] -> [Only Int64] -> Either StoreError ()
validateWriteSettings [Only 3] [Only 1] = Right ()
validateWriteSettings _ _ = Left StoreFault

checkSettings :: TxMode -> Connection -> IO (Either StoreError ())
checkSettings mode connection = do
    foreignKeys <- SQL.query_ connection "PRAGMA foreign_keys"
    trustedSchema <- SQL.query_ connection "PRAGMA trusted_schema"
    busyTimeout <- SQL.query_ connection "PRAGMA busy_timeout"
    journal <- SQL.query_ connection "PRAGMA main.journal_mode"
    pure (validateSettings mode foreignKeys trustedSchema busyTimeout journal)

validateSettings :: TxMode -> [Only Int64] -> [Only Int64] -> [Only Int64] -> [Only Text] -> Either StoreError ()
validateSettings mode [Only 1] [Only 0] [Only 0] [Only journal]
    | journal `elem` supported = Right ()
  where
    supported = case mode of
        ReadMode -> ["delete", "truncate", "persist", "memory", "wal"]
        WriteMode -> ["delete"]
validateSettings _ _ _ _ _ = Left StoreFault

-- | Run a step that changes nothing while another connection blocks it, and wait for that connection with 'whileBlocked'.
waitCheck :: Wait -> IO a -> IO (Either StoreError a)
waitCheck wait = whileBlocked wait (either (== StoreBusy) (const False)) . storeCheck

storeCheck :: IO a -> IO (Either StoreError a)
storeCheck action =
    fmap (first (const StoreCorrupt)) (catchConversionErrors action) `catch` \err ->
        pure . Left $ case SQL.sqlError err of
            SQLite.ErrorBusy -> StoreBusy
            SQLite.ErrorLocked -> StoreBusy
            _ -> StoreFault

------------------------------------------------------------------------
-- Transaction actions
------------------------------------------------------------------------

askContext :: Tx mode tx TxContext
askContext = Tx (pure . Right)

liftTxIO :: IO a -> Tx mode tx a
liftTxIO action = Tx (\_ -> Right <$> action)

checked :: Either StoreError a -> Tx mode tx a
checked result = Tx (\_ -> pure result)

decoded :: Either CodecError a -> Tx mode tx a
decoded = checked . first (const StoreCorrupt)
