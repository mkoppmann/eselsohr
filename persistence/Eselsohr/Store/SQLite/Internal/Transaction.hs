{- |
Module      : Eselsohr.Store.SQLite.Internal.Transaction
Description : Read and write transaction actions and runners

The type of an action says whether it may write and binds it to the transaction in which it can run.
An operation for a link never gets the connection, so it can’t use it after the transaction. Only a creation brings its own, to install the schema.
Only a t'WriteTx' can use 'execute', because a t'ReadTx' lacks the settings that make a write durable and overwrite deleted content.
The statement of a 'query' must change nothing, which nothing checks.

The runners commit successful results, and roll back failures while preserving unexpected exceptions.
The connection has to come from 'Eselsohr.Store.SQLite.Open.withExistingFile', which sets and checks what every transaction relies on, such as foreign keys.
The caller must use it exclusively and leave its opening callback on failure, so that the connection closes.

If another connection blocks the start or the commit, the runners wait for it for a limited time before they fail with 'StoreBusy'.
The action runs once, after the wait for the start, so its queries and its clock see the state that the other connection left behind.
A write holds its locks while its commit waits, which keeps out other writes and new reads, so only the reads in progress delay it.
-}
module Eselsohr.Store.SQLite.Internal.Transaction
    ( -- * Transaction types
      StoreError (..)
    , TxMode (..)
    , Tx
    , ReadTx
    , WriteTx

      -- * Running transactions
    , runReadTx
    , runWriteTx

      -- * Transaction actions
    , recheckCollection
    , query
    , queryNamed
    , execute
    , executeMany
    , executeReturning
    , updateRow
    , liftTxIO
    , checked
    , decoded
    ) where

import Control.Exception (SomeException, catch, mask, throwIO, try)
import Control.Monad (ap, join, unless, void, when)
import Data.Bifunctor (first)
import Data.Int (Int64)
import Data.Text (Text)
import Database.SQLite.Simple (Connection (..), Only (..))
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3 qualified as SQLite
import Database.SQLite3.Direct qualified as Direct
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.SQLite.Codec (CodecError, catchConversionErrors)
import Eselsohr.Store.SQLite.Internal.Steps (inOrder)
import Eselsohr.Store.SQLite.Open (OpenError (..), checkCollection)
import Eselsohr.Store.SQLite.Wait (Wait, requestWait, whileBlocked)

------------------------------------------------------------------------
-- Transaction types
------------------------------------------------------------------------

data StoreError
    = StoreDenied
    | StoreBusy
    | StoreCorrupt
    | StoreFault
    | -- | The commit failed, but the change can be stored nevertheless.
      StoreUnconfirmed
    | StoreTransactionActive
    deriving stock (Eq, Show)

data TxMode = ReadMode | WriteMode

type role Tx nominal nominal representational
newtype Tx (mode :: TxMode) tx a = Tx (Connection -> IO (Either StoreError a))

type ReadTx tx = Tx ReadMode tx
type WriteTx tx = Tx WriteMode tx

instance Functor (Tx mode tx) where
    fmap f (Tx action) = Tx (fmap (fmap f) . action)

instance Applicative (Tx mode tx) where
    pure value = Tx (\_ -> pure (Right value))
    (<*>) = ap

instance Monad (Tx mode tx) where
    Tx action >>= next = Tx $ \connection -> do
        result <- action connection
        case result of
            Left err -> pure (Left err)
            Right value -> case next value of
                Tx following -> following connection

------------------------------------------------------------------------
-- Running transactions
------------------------------------------------------------------------

-- | Neither this nor 'runWriteTx' authorizes anything.
runReadTx :: Connection -> (forall tx. ReadTx tx a) -> IO (Either StoreError a)
runReadTx connection action = case action of Tx perform -> runTransaction ReadMode requestWait connection (perform connection)

-- | Only the start waits this long, because a waiting commit keeps out new reads.
runWriteTx :: Wait -> Connection -> (forall tx. WriteTx tx a) -> IO (Either StoreError a)
runWriteTx wait connection action = case action of Tx perform -> runTransaction WriteMode wait connection (perform connection)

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
beginTransaction mode wait connection = inOrder $ case mode of
    ReadMode -> [checkInactive connection, begin "BEGIN DEFERRED"]
    WriteMode -> [checkInactive connection, join <$> waitCheck wait (configureWrite connection), begin "BEGIN IMMEDIATE"]
  where
    begin = waitCheck wait . SQL.execute_ connection

checkInactive :: Connection -> IO (Either StoreError ())
checkInactive connection = do
    autocommit <- Direct.getAutoCommit (connectionHandle connection)
    pure (unless autocommit (Left StoreTransactionActive))

runBody :: TxMode -> Connection -> IO (Either StoreError a) -> IO (Either StoreError a)
runBody mode connection action = do
    ready <- join <$> waitCheck requestWait (lockForReading connection >> checkJournal mode connection)
    case ready of
        Left err -> pure (Left err)
        Right () -> action

-- | Take the read lock before the action, because a DEFERRED transaction takes it only in its first query.
lockForReading :: Connection -> IO ()
lockForReading connection = void (SQL.query_ connection "PRAGMA main.schema_version" :: IO [Only Int64])

-- | Another program can change the journal mode of the file until a write locks it. A read works with every mode.
checkJournal :: TxMode -> Connection -> IO (Either StoreError ())
checkJournal ReadMode _ = pure (Right ())
checkJournal WriteMode connection = do
    journal <- SQL.query_ connection "PRAGMA main.journal_mode"
    pure (unless (journal == [Only ("delete" :: Text)]) (Left StoreFault))

commitOnSuccess :: Connection -> Either StoreError a -> IO (Either StoreError a)
commitOnSuccess _ (Left err) = pure (Left err)
commitOnSuccess connection (Right value) = do
    committed <- waitCheck requestWait (SQL.execute_ connection "COMMIT")
    pure $ case committed of
        Right () -> Right value
        Left StoreBusy -> Left StoreBusy
        Left _ -> Left StoreUnconfirmed

-- | A rollback that fails changes nothing about the result, because closing the connection rolls back too.
finishTransaction :: Connection -> Either SomeException (Either StoreError a) -> IO (Either StoreError a)
finishTransaction _ (Right (Right value)) = pure (Right value)
finishTransaction connection outcome = do
    active <- not <$> Direct.getAutoCommit (connectionHandle connection)
    when active . void $ storeCheck (SQL.execute_ connection "ROLLBACK")
    either throwIO pure outcome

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

-- | Repeat a step while another connection blocks it, which must change nothing in this case.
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

-- | Check the identity and the version of the file again, because another program could have changed it since it was opened.
recheckCollection :: CollectionId -> Tx mode tx ()
recheckCollection collection = Tx (\connection -> first openingError <$> checkCollection connection collection)
  where
    openingError = \case
        InvalidMetadata -> StoreCorrupt
        Busy -> StoreBusy
        _ -> StoreFault

query :: (SQL.ToRow parameters, SQL.FromRow row) => SQL.Query -> parameters -> Tx mode tx [row]
query statement parameters = Tx $ \connection -> Right <$> SQL.query connection statement parameters

queryNamed :: (SQL.FromRow row) => SQL.Query -> [SQL.NamedParam] -> Tx mode tx [row]
queryNamed statement parameters = Tx $ \connection -> Right <$> SQL.queryNamed connection statement parameters

execute :: (SQL.ToRow parameters) => SQL.Query -> parameters -> WriteTx tx ()
execute statement parameters = Tx $ \connection -> Right <$> SQL.execute connection statement parameters

executeMany :: (SQL.ToRow parameters) => SQL.Query -> [parameters] -> WriteTx tx ()
executeMany statement parameters = Tx $ \connection -> Right <$> SQL.executeMany connection statement parameters

executeReturning :: (SQL.ToRow parameters, SQL.FromRow row) => SQL.Query -> parameters -> WriteTx tx [row]
executeReturning = query

-- | Update one row that the transaction has read before, so any other number of changed rows is corruption.
updateRow :: (SQL.ToRow parameters) => SQL.Query -> parameters -> WriteTx tx ()
updateRow statement parameters = do
    execute statement parameters
    count <- Tx (fmap Right . SQL.changes)
    checked $ unless (count == 1) (Left StoreCorrupt)

-- | Run any other action inside the transaction, such as a generator.
liftTxIO :: IO a -> Tx mode tx a
liftTxIO action = Tx (\_ -> Right <$> action)

checked :: Either StoreError a -> Tx mode tx a
checked result = Tx (\_ -> pure result)

decoded :: Either CodecError a -> Tx mode tx a
decoded = checked . first (const StoreCorrupt)
