{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}

{- |
Module      : Eselsohr.SQLite.Foreign
Description : The C functions and constants of SQLite that Eselsohr uses

"Eselsohr.SQLite" keeps the rules under which these functions are safe, so nothing else in the application imports this module.
The C compiler compares each import with @sqlite3.h@, and <https://www.sqlite.org/c3ref/funclist.html> describes them.

A function that reads or writes a file is @safe@, so that other threads go on meanwhile.
-}
module Eselsohr.SQLite.Foreign
    ( -- * Connections
      Database
    , Connection (..)
    , openDatabase
    , closeDatabase
    , setOption
    , optionDefensive
    , controlFile
    , controlPersistentLog
    , isAutocommit
    , changedRows
    , errorCode
    , errorText
    , libraryVersion

      -- * Statements
    , Prepared
    , prepare
    , withoutVirtualTables
    , step
    , reset
    , finalize

      -- * Parameters
    , parameterCount
    , parameterIndex
    , bindNull
    , bindInteger
    , bindReal
    , bindText
    , bindBlob
    , copied
    , utf8

      -- * Columns
    , columnCount
    , columnType
    , columnInteger
    , columnReal
    , columnText
    , columnBlob
    , columnBytes
    , typeInteger
    , typeReal
    , typeText
    , typeBlob

      -- * Flags for opening
    , openReadWrite
    , openCreate
    , openMemory
    , openPrivateCache
    , openNoFollow

      -- * Result codes
    , resultOk
    , resultRow
    , resultDone
    , resultError
    , resultBusy
    , resultLocked
    , resultNoMemory
    , resultCorrupt
    , resultCannotOpen
    , resultNotDatabase
    ) where

import Control.Concurrent.MVar (MVar)
import Data.Int (Int64)
import Data.Word (Word64)
import Foreign.C.ConstPtr (ConstPtr (..))
import Foreign.C.String (CString)
import Foreign.C.Types (CChar, CDouble (..), CInt (..), CUChar (..), CUInt (..))
import Foreign.Ptr (Ptr)

------------------------------------------------------------------------
-- Connections
------------------------------------------------------------------------

data {-# CTYPE "sqlite3" #-} Database

-- | The open database, or 'Nothing' after its end. Whoever uses the pointer has to hold the variable meanwhile.
newtype Connection = Connection (MVar (Maybe (Ptr Database)))

foreign import capi safe "sqlite3.h sqlite3_open_v2" openDatabase :: CString -> Ptr (Ptr Database) -> CInt -> CString -> IO CInt
foreign import capi safe "sqlite3.h sqlite3_close" closeDatabase :: Ptr Database -> IO CInt

-- | The option decides which arguments follow. 'optionDefensive' takes a number and where to write the new value, which can be null.
foreign import capi unsafe "sqlite3.h sqlite3_db_config" setOption :: Ptr Database -> CInt -> CInt -> Ptr CInt -> IO CInt

foreign import capi "sqlite3.h value SQLITE_DBCONFIG_DEFENSIVE" optionDefensive :: CInt

-- | The operation decides what the pointer means. 'controlPersistentLog' reads a number from it, and replaces a negative one.
foreign import capi unsafe "sqlite3.h sqlite3_file_control" controlFile :: Ptr Database -> CString -> CInt -> Ptr CInt -> IO CInt

foreign import capi "sqlite3.h value SQLITE_FCNTL_PERSIST_WAL" controlPersistentLog :: CInt

foreign import capi unsafe "sqlite3.h sqlite3_get_autocommit" isAutocommit :: Ptr Database -> IO CInt
foreign import capi unsafe "sqlite3.h sqlite3_changes" changedRows :: Ptr Database -> IO CInt
foreign import capi unsafe "sqlite3.h sqlite3_errcode" errorCode :: Ptr Database -> IO CInt
foreign import capi unsafe "sqlite3.h sqlite3_errmsg" errorText :: Ptr Database -> IO (ConstPtr CChar)
foreign import capi unsafe "sqlite3.h sqlite3_libversion_number" libraryVersion :: CInt

------------------------------------------------------------------------
-- Statements
------------------------------------------------------------------------

data {-# CTYPE "sqlite3_stmt" #-} Prepared

foreign import capi safe "sqlite3.h sqlite3_prepare_v3" prepare :: Ptr Database -> CString -> CInt -> CUInt -> Ptr (Ptr Prepared) -> Ptr (ConstPtr CChar) -> IO CInt
foreign import capi "sqlite3.h value SQLITE_PREPARE_NO_VTAB" withoutVirtualTables :: CUInt
foreign import capi safe "sqlite3.h sqlite3_step" step :: Ptr Prepared -> IO CInt
foreign import capi safe "sqlite3.h sqlite3_reset" reset :: Ptr Prepared -> IO CInt
foreign import capi safe "sqlite3.h sqlite3_finalize" finalize :: Ptr Prepared -> IO CInt

------------------------------------------------------------------------
-- Parameters
------------------------------------------------------------------------

foreign import capi unsafe "sqlite3.h sqlite3_bind_parameter_count" parameterCount :: Ptr Prepared -> IO CInt
foreign import capi unsafe "sqlite3.h sqlite3_bind_parameter_index" parameterIndex :: Ptr Prepared -> CString -> IO CInt
foreign import capi unsafe "sqlite3.h sqlite3_bind_null" bindNull :: Ptr Prepared -> CInt -> IO CInt
foreign import capi unsafe "sqlite3.h sqlite3_bind_int64" bindInteger :: Ptr Prepared -> CInt -> Int64 -> IO CInt
foreign import capi unsafe "sqlite3.h sqlite3_bind_double" bindReal :: Ptr Prepared -> CInt -> CDouble -> IO CInt
foreign import capi unsafe "sqlite3.h sqlite3_bind_text64" bindText :: Ptr Prepared -> CInt -> CString -> Word64 -> Ptr () -> CUChar -> IO CInt
foreign import capi unsafe "sqlite3.h sqlite3_bind_blob64" bindBlob :: Ptr Prepared -> CInt -> CString -> Word64 -> Ptr () -> IO CInt

-- | In the place of a function that would free the bytes, this lets SQLite copy them.
foreign import capi "sqlite3.h value SQLITE_TRANSIENT" copied :: Ptr ()

foreign import capi "sqlite3.h value SQLITE_UTF8" utf8 :: CUChar

------------------------------------------------------------------------
-- Columns
------------------------------------------------------------------------

foreign import capi unsafe "sqlite3.h sqlite3_column_count" columnCount :: Ptr Prepared -> IO CInt
foreign import capi unsafe "sqlite3.h sqlite3_column_type" columnType :: Ptr Prepared -> CInt -> IO CInt
foreign import capi unsafe "sqlite3.h sqlite3_column_int64" columnInteger :: Ptr Prepared -> CInt -> IO Int64
foreign import capi unsafe "sqlite3.h sqlite3_column_double" columnReal :: Ptr Prepared -> CInt -> IO CDouble
foreign import capi unsafe "sqlite3.h sqlite3_column_text" columnText :: Ptr Prepared -> CInt -> IO (ConstPtr CUChar)
foreign import capi unsafe "sqlite3.h sqlite3_column_blob" columnBlob :: Ptr Prepared -> CInt -> IO (ConstPtr ())

-- | The number of bytes that the preceding 'columnText' or 'columnBlob' returned.
foreign import capi unsafe "sqlite3.h sqlite3_column_bytes" columnBytes :: Ptr Prepared -> CInt -> IO CInt

foreign import capi "sqlite3.h value SQLITE_INTEGER" typeInteger :: CInt
foreign import capi "sqlite3.h value SQLITE_FLOAT" typeReal :: CInt
foreign import capi "sqlite3.h value SQLITE_TEXT" typeText :: CInt
foreign import capi "sqlite3.h value SQLITE_BLOB" typeBlob :: CInt

------------------------------------------------------------------------
-- Flags for opening
------------------------------------------------------------------------

foreign import capi "sqlite3.h value SQLITE_OPEN_READWRITE" openReadWrite :: CInt
foreign import capi "sqlite3.h value SQLITE_OPEN_CREATE" openCreate :: CInt
foreign import capi "sqlite3.h value SQLITE_OPEN_MEMORY" openMemory :: CInt
foreign import capi "sqlite3.h value SQLITE_OPEN_PRIVATECACHE" openPrivateCache :: CInt
foreign import capi "sqlite3.h value SQLITE_OPEN_NOFOLLOW" openNoFollow :: CInt

------------------------------------------------------------------------
-- Result codes
------------------------------------------------------------------------

foreign import capi "sqlite3.h value SQLITE_OK" resultOk :: CInt
foreign import capi "sqlite3.h value SQLITE_ROW" resultRow :: CInt
foreign import capi "sqlite3.h value SQLITE_DONE" resultDone :: CInt
foreign import capi "sqlite3.h value SQLITE_ERROR" resultError :: CInt
foreign import capi "sqlite3.h value SQLITE_BUSY" resultBusy :: CInt
foreign import capi "sqlite3.h value SQLITE_LOCKED" resultLocked :: CInt
foreign import capi "sqlite3.h value SQLITE_NOMEM" resultNoMemory :: CInt
foreign import capi "sqlite3.h value SQLITE_CORRUPT" resultCorrupt :: CInt
foreign import capi "sqlite3.h value SQLITE_CANTOPEN" resultCannotOpen :: CInt
foreign import capi "sqlite3.h value SQLITE_NOTADB" resultNotDatabase :: CInt
