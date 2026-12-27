{- |
Module      : Eselsohr.SQLite
Description : Typed access to the SQLite library of the system

A caller runs the text of a statement with its parameters and gets all rows at once, so it never holds a prepared statement.
Any use of a connection after its end fails with an exception, and threads that share one take turns for each statement.
So no use of this module can access freed memory.

A failure of SQLite is a t'DatabaseError', a row that doesn’t have the requested types a t'ConversionError', and a mistake of the caller a t'MisuseError'.
SQLite only runs the first statement of a text and ignores the others.

A statement that uses a virtual table fails, because a file could otherwise reach full-text search, where many weaknesses of SQLite are.
A few pragmas and functions still read such a table, for example in a constraint of the file, so refuse a file that contains one.
-}
module Eselsohr.SQLite
    ( -- * Connections
      Connection
    , openFile
    , withMemory
    , close
    , inTransaction
    , isLibrarySupported

      -- * Statements
    , Statement
    , execute
    , execute_
    , executeMany
    , query
    , query_
    , queryNamed
    , changes

      -- * Parameters
    , Value (..)
    , ToValue (..)
    , ToRow (..)
    , Named (..)

      -- * Rows
    , FromValue (..)
    , FromRow (..)
    , RowReader
    , column
    , Only (..)

      -- * Errors
    , DatabaseError (..)
    , ErrorKind (..)
    , ConversionError (..)
    , MisuseError (..)
    ) where

import Control.Concurrent.MVar (modifyMVar_, newMVar, withMVar)
import Control.Exception (Exception, bracket, mask_, onException, throwIO, uninterruptibleMask_)
import Control.Monad (forM, forM_, unless, void, when, zipWithM_)
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Int (Int64)
import Data.List (nub)
import Data.String (IsString)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8', decodeUtf8Lenient, encodeUtf8)
import Eselsohr.SQLite.Foreign (Connection (..), Database, Prepared)
import Eselsohr.SQLite.Foreign qualified as Foreign
import Foreign.C.ConstPtr (ConstPtr (..))
import Foreign.C.Types (CDouble (..), CInt)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)

------------------------------------------------------------------------
-- Errors
------------------------------------------------------------------------

-- | What SQLite reports, with a message that can name tables and columns.
data DatabaseError = DatabaseError
    { errorKind :: ErrorKind
    , errorMessage :: Text
    }
    deriving stock (Eq, Show)

instance Exception DatabaseError

data ErrorKind
    = -- | Another connection holds a lock.
      Blocked
    | -- | The file can’t be opened.
      Unopenable
    | -- | The file is damaged or no database.
      Damaged
    | -- | The statement doesn’t fit the database, for example because a table is missing, or fails while it runs.
      Rejected
    | -- | Any other result code.
      Failed CInt
    deriving stock (Eq, Show)

-- | A row has another number of columns or other types than requested, or a text that isn’t UTF-8.
data ConversionError = ConversionError
    deriving stock (Eq, Show)

instance Exception ConversionError

-- | The connection is closed, the statement is empty, or its parameters don’t match the given values.
newtype MisuseError = MisuseError Text
    deriving stock (Eq, Show)

instance Exception MisuseError

kindOf :: CInt -> ErrorKind
kindOf code
    | code == Foreign.resultBusy || code == Foreign.resultLocked = Blocked
    | code == Foreign.resultCannotOpen = Unopenable
    | code == Foreign.resultCorrupt || code == Foreign.resultNotDatabase = Damaged
    | code == Foreign.resultError = Rejected
    | otherwise = Failed code

-- | Throw the last error of the database, which has this code.
throwLast :: Ptr Database -> CInt -> IO a
throwLast database code = do
    message <- Foreign.errorText database >>= ByteString.packCString . unConstPtr
    throwIO (DatabaseError (kindOf code) (decodeUtf8Lenient message))

check :: Ptr Database -> CInt -> IO ()
check database code = unless (code == Foreign.resultOk) (throwLast database code)

------------------------------------------------------------------------
-- Connections
------------------------------------------------------------------------

-- | SQLite 3.44 is the first version that sorts the arguments of an aggregate function.
isLibrarySupported :: Bool
isLibrarySupported = Foreign.libraryVersion >= 3044000

-- | Open an existing file by the bytes of its absolute path, which contains no symbolic link, and fall back to reading if it can’t be written.
openFile :: ByteString -> IO Connection
openFile path = open path (Foreign.openReadWrite .|. Foreign.openPrivateCache .|. Foreign.openNoFollow)

-- | Use a new database that is only in memory.
withMemory :: (Connection -> IO a) -> IO a
withMemory = bracket (open ":memory:" (Foreign.openReadWrite .|. Foreign.openCreate .|. Foreign.openMemory)) close

-- | SQLite nearly always returns a database to close, even if it can’t open the file.
open :: ByteString -> CInt -> IO Connection
open path flags = mask_ $ do
    (code, database) <- ByteString.useAsCString path $ \name -> alloca $ \pointer -> do
        code <- Foreign.openDatabase name pointer flags nullPtr
        (code,) <$> peek pointer
    when (database == nullPtr) (throwIO (DatabaseError (kindOf code) "out of memory"))

    (check database code >> unifySettings database) `onException` Foreign.closeDatabase database
    Connection <$> newMVar (Just database)

{- | Undo what the SQLite of macOS presets: the defensive mode, which ignores @journal_mode = OFF@, and keeping the files of a write-ahead log.
The second call fails for a database in memory, which has no such files.
-}
unifySettings :: Ptr Database -> IO ()
unifySettings database = do
    Foreign.setOption database Foreign.optionDefensive 0 nullPtr >>= check database
    void . ByteString.useAsCString "main" $ \name -> with 0 (Foreign.controlFile database name Foreign.controlPersistentLog)

{- | End a connection and roll back its transaction. To repeat this changes nothing.
No exception interrupts the wait for a statement of another thread, since the connection would then stay open forever.
-}
close :: Connection -> IO ()
close (Connection variable) = uninterruptibleMask_ . modifyMVar_ variable $ \database -> do
    forM_ database (\open' -> Foreign.closeDatabase open' >>= check open')
    pure Nothing

withDatabase :: Connection -> (Ptr Database -> IO a) -> IO a
withDatabase (Connection variable) use = withMVar variable (maybe (throwIO (MisuseError "The connection is closed.")) use)

inTransaction :: Connection -> IO Bool
inTransaction connection = (== 0) <$> withDatabase connection Foreign.isAutocommit

------------------------------------------------------------------------
-- Statements
------------------------------------------------------------------------

-- | The text of a statement, which comes from the source, while everything else is a parameter.
newtype Statement = Statement Text
    deriving stock (Eq, Show)
    deriving newtype (IsString, Semigroup)

-- | Run a statement to its end, and ignore its rows.
execute :: (ToRow parameters) => Connection -> Statement -> parameters -> IO ()
execute connection statement parameters = executeMany connection statement [parameters]

execute_ :: Connection -> Statement -> IO ()
execute_ connection statement = execute connection statement ()

-- | Run a statement once for each row of parameters.
executeMany :: (ToRow parameters) => Connection -> Statement -> [parameters] -> IO ()
executeMany connection statement rows = withPrepared connection statement $ \database prepared ->
    forM_ rows $ \parameters -> do
        bindRow database prepared (toRow parameters)
        ignoreRows database prepared
        -- This repeats the result of the last step, which was no error.
        void (Foreign.reset prepared)

query :: (ToRow parameters, FromRow row) => Connection -> Statement -> parameters -> IO [row]
query connection statement parameters = withPrepared connection statement $ \database prepared -> do
    bindRow database prepared (toRow parameters)
    readRows database prepared

query_ :: (FromRow row) => Connection -> Statement -> IO [row]
query_ connection statement = query connection statement ()

-- | Every parameter of the statement needs one value, and every value a parameter.
queryNamed :: (FromRow row) => Connection -> Statement -> [Named] -> IO [row]
queryNamed connection statement parameters = withPrepared connection statement $ \database prepared -> do
    expectParameters prepared (length parameters)
    indexes <- forM parameters $ \(name := value) -> do
        index <- ByteString.useAsCString (encodeUtf8 name) (Foreign.parameterIndex prepared)
        when (index == 0) (throwIO (MisuseError ("The statement has no parameter " <> name <> ".")))
        index <$ bind database prepared index (toValue value)
    unless (nub indexes == indexes) (throwIO (MisuseError "A parameter has two values."))
    readRows database prepared

-- | The number of rows that the last statement which writes has changed, without those of triggers and foreign keys.
changes :: Connection -> IO Int
changes connection = fromIntegral <$> withDatabase connection Foreign.changedRows

withPrepared :: Connection -> Statement -> (Ptr Database -> Ptr Prepared -> IO a) -> IO a
withPrepared connection (Statement text) use = withDatabase connection $ \database ->
    bracket (prepare database text) Foreign.finalize (use database)

prepare :: Ptr Database -> Text -> IO (Ptr Prepared)
prepare database text = ByteString.useAsCString (encodeUtf8 text) $ \sql -> alloca $ \pointer -> do
    Foreign.prepare database sql (-1) Foreign.withoutVirtualTables pointer nullPtr >>= check database
    prepared <- peek pointer
    prepared <$ when (prepared == nullPtr) (throwIO (MisuseError "The statement is empty."))

-- | Whether the statement has returned a row instead of its end.
step :: Ptr Database -> Ptr Prepared -> IO Bool
step database prepared = do
    code <- Foreign.step prepared
    unless (code == Foreign.resultRow || code == Foreign.resultDone) (throwLast database code)
    pure (code == Foreign.resultRow)

ignoreRows :: Ptr Database -> Ptr Prepared -> IO ()
ignoreRows database prepared = step database prepared >>= (`when` ignoreRows database prepared)

readRows :: (FromRow row) => Ptr Database -> Ptr Prepared -> IO [row]
readRows database prepared = go []
  where
    go found = do
        more <- step database prepared
        if more then readRow >>= go . (: found) else pure (reverse found)

    -- After a change of the schema by another connection, only the first step finds out how many columns there are.
    readRow = do
        count <- Foreign.columnCount prepared
        values <- mapM (readColumn database prepared) [0 .. count - 1]
        maybe (throwIO ConversionError) pure (fromColumns values)

------------------------------------------------------------------------
-- Values
------------------------------------------------------------------------

data Value = Null | Integer Int64 | Real Double | Text Text | Blob ByteString
    deriving stock (Eq, Show)

expectParameters :: Ptr Prepared -> Int -> IO ()
expectParameters prepared count = do
    expected <- Foreign.parameterCount prepared
    unless (fromIntegral expected == count) (throwIO (MisuseError "The number of parameters differs from that of the values."))

bindRow :: Ptr Database -> Ptr Prepared -> [Value] -> IO ()
bindRow database prepared values = do
    expectParameters prepared (length values)
    zipWithM_ (bind database prepared) [1 ..] values

bind :: Ptr Database -> Ptr Prepared -> CInt -> Value -> IO ()
bind database prepared index value = (check database =<<) $ case value of
    Null -> Foreign.bindNull prepared index
    Integer number -> Foreign.bindInteger prepared index number
    Real number -> Foreign.bindReal prepared index (CDouble number)
    -- SQLite would take a null pointer for a missing value, but this function doesn’t pass one for an empty string.
    Text text -> ByteString.useAsCStringLen (encodeUtf8 text) $ \(bytes, size) ->
        Foreign.bindText prepared index bytes (fromIntegral size) Foreign.copied Foreign.utf8
    Blob blob -> ByteString.useAsCStringLen blob $ \(bytes, size) ->
        Foreign.bindBlob prepared index bytes (fromIntegral size) Foreign.copied

readColumn :: Ptr Database -> Ptr Prepared -> CInt -> IO Value
readColumn database prepared index = Foreign.columnType prepared index >>= valueOf
  where
    valueOf kind
        | kind == Foreign.typeInteger = Integer <$> Foreign.columnInteger prepared index
        | kind == Foreign.typeReal = (\(CDouble number) -> Real number) <$> Foreign.columnReal prepared index
        | kind == Foreign.typeText = Foreign.columnText prepared index >>= bytesAt >>= either (const (throwIO ConversionError)) (pure . Text) . decodeUtf8'
        | kind == Foreign.typeBlob = Blob <$> (Foreign.columnBlob prepared index >>= bytesAt)
        | otherwise = pure Null

    -- An empty blob is a null pointer too.
    bytesAt :: ConstPtr a -> IO ByteString
    bytesAt (ConstPtr pointer) = do
        code <- Foreign.errorCode database
        when (pointer == nullPtr && code == Foreign.resultNoMemory) (throwLast database code)
        size <- Foreign.columnBytes prepared index
        ByteString.packCStringLen (castPtr pointer, fromIntegral size)

------------------------------------------------------------------------
-- Parameters
------------------------------------------------------------------------

class ToValue a where
    toValue :: a -> Value

instance ToValue Value where toValue = id
instance ToValue Int64 where toValue = Integer
instance ToValue Int where toValue = Integer . fromIntegral
instance ToValue Bool where toValue = Integer . fromIntegral . fromEnum
instance ToValue Text where toValue = Text
instance ToValue ByteString where toValue = Blob
instance (ToValue a) => ToValue (Maybe a) where toValue = maybe Null toValue

class ToRow a where
    toRow :: a -> [Value]

instance ToRow () where toRow () = []
instance (ToValue a) => ToRow (Only a) where toRow (Only a) = [toValue a]
instance (ToValue a) => ToRow [a] where toRow = map toValue
instance (ToValue a, ToValue b) => ToRow (a, b) where toRow (a, b) = [toValue a, toValue b]

-- | A value for the parameter with this name, which begins with a colon.
data Named where
    (:=) :: (ToValue a) => Text -> a -> Named

infixr 1 :=

------------------------------------------------------------------------
-- Rows
------------------------------------------------------------------------

-- | A row with one column.
newtype Only a = Only {fromOnly :: a}
    deriving stock (Eq, Show)

class FromValue a where
    fromValue :: Value -> Maybe a

instance FromValue Value where fromValue = Just

instance FromValue Int64 where
    fromValue = \case
        Integer number -> Just number
        _ -> Nothing

instance FromValue Int where fromValue = fmap (fromIntegral @Int64) . fromValue

instance FromValue Bool where
    fromValue = \case
        Integer 0 -> Just False
        Integer 1 -> Just True
        _ -> Nothing

instance FromValue Text where
    fromValue = \case
        Text text -> Just text
        _ -> Nothing

instance FromValue ByteString where
    fromValue = \case
        Blob bytes -> Just bytes
        _ -> Nothing

instance (FromValue a) => FromValue (Maybe a) where
    fromValue = \case
        Null -> Just Nothing
        value -> Just <$> fromValue value

-- | Take the columns of a row from left to right.
newtype RowReader a = RowReader ([Value] -> Maybe (a, [Value]))
    deriving stock (Functor)

instance Applicative RowReader where
    pure value = RowReader (Just . (value,))
    RowReader function <*> RowReader argument = RowReader $ \values -> do
        (apply, rest) <- function values
        (value, others) <- argument rest
        pure (apply value, others)

column :: (FromValue a) => RowReader a
column = RowReader $ \case
    [] -> Nothing
    value : rest -> (,rest) <$> fromValue value

class FromRow a where
    fromRow :: RowReader a

fromColumns :: (FromRow a) => [Value] -> Maybe a
fromColumns values = case read' values of
    Just (row, []) -> Just row
    _ -> Nothing
  where
    RowReader read' = fromRow

instance (FromValue a) => FromRow (Only a) where fromRow = Only <$> column
instance (FromValue a, FromValue b) => FromRow (a, b) where fromRow = (,) <$> column <*> column
instance (FromValue a, FromValue b, FromValue c) => FromRow (a, b, c) where fromRow = (,,) <$> column <*> column <*> column
instance (FromValue a, FromValue b, FromValue c, FromValue d, FromValue e) => FromRow (a, b, c, d, e) where fromRow = (,,,,) <$> column <*> column <*> column <*> column <*> column
instance (FromValue a) => FromRow [a] where fromRow = RowReader (fmap (,[]) . traverse fromValue)
