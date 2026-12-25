{- |
Module      : Eselsohr.Store.SQLite.Check
Description : Checking a copy of a collection

'checkCopy' decides whether a file is a complete collection with the schema of a new one, and says which collection it is.
'checkCopyOf' also refuses the file of another collection than the expected one.

A file from elsewhere can define views, triggers, and virtual tables, which SQLite would run with the queries of the application.
The first checks therefore read only the header, the schema version, and the definitions, and nothing reads a table before these definitions turned out to be those of a new collection.
The other checks look for damage, and for the owner’s grant, without which nobody could open the collection.

An accepted copy can still contain articles and grants that don’t decode, because every operation validates the rows that it reads.
The checks don’t show who made the file either.
-}
module Eselsohr.Store.SQLite.Check
    ( CopyError (..)
    , checkCopy
    , checkCopyOf
    , inOrder
    ) where

import Control.Exception (IOException, handle)
import Control.Monad (unless, void)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Int (Int64)
import Database.SQLite.Simple (Connection, SQLData (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.SQLite.Open (OpenError (..), storedIdentity)
import Eselsohr.Store.SQLite.Schema (checkSchemaObjects, checkSchemaVersion)
import Eselsohr.Store.SQLite.Schema qualified as Schema
import System.IO (Handle, SeekMode (..), hFileSize, hSeek)

-- | Why a copy is refused, in the order of the checks. 'Damaged' also reports a file that can’t be read for another reason.
data CopyError
    = -- | The file doesn’t start like a database of SQLite.
      NotDatabase
    | -- | The file expects another journal than the application, such as a write-ahead log.
      UnsupportedJournal
    | -- | The file is shorter or longer than its header says.
      WrongLength
    | UnsupportedVersion
    | ForeignSchema
    | -- | The identity is missing, repeated, malformed, or not the expected one, or its page is damaged.
      InvalidIdentity
    | Damaged
    | -- | The owner deleted the collection, so it contains neither grants nor articles.
      Deleted
    | -- | The collection contains something, but not exactly one owner grant.
      NoOwner
    | -- | The depth of a grant isn’t one more than the one of its parent.
      MisplacedGrant
    deriving stock (Eq, Show)

{- | Check a file through a readable handle and a connection to the same file, and return the identity of its collection.
Nobody else may use the file, and no journal may lie beside it, because SQLite would apply it after the header was checked.
The check moves the position of the handle.
The connection has to come from 'Eselsohr.Store.SQLite.Open.withExistingFile', whose settings keep SQLite from trusting a foreign schema.
-}
checkCopy :: Handle -> Connection -> IO (Either CopyError CollectionId)
checkCopy = checkMatching (const True)

-- | Check a file that should contain this collection. 'Deleted' then means that its owner deleted this one.
checkCopyOf :: CollectionId -> Handle -> Connection -> IO (Either CopyError ())
checkCopyOf expected file connection = void <$> checkMatching (== expected) file connection

checkMatching :: (CollectionId -> Bool) -> Handle -> Connection -> IO (Either CopyError CollectionId)
checkMatching matches file connection = do
    known <- inOrder [checkHeader file, distrustPages connection, checkVersion connection, checkSchema connection]
    case known of
        Left err -> pure (Left err)
        Right () -> do
            identity <- storedIdentity connection
            case identity of
                Left InvalidMetadata -> pure (Left InvalidIdentity)
                Left _ -> pure (Left Damaged)
                Right collection | not (matches collection) -> pure (Left InvalidIdentity)
                Right collection -> fmap (collection <$) (inOrder [checkIntegrity connection, checkIndexes connection, checkOwner connection, checkDepths connection])

-- | Run steps until one of them fails.
inOrder :: [IO (Either e ())] -> IO (Either e ())
inOrder [] = pure (Right ())
inOrder (step : later) = step >>= either (pure . Left) (const (inOrder later))

------------------------------------------------------------------------
-- Before a table is read
------------------------------------------------------------------------

checkHeader :: Handle -> IO (Either CopyError ())
checkHeader file = handle (\(_ :: IOException) -> pure (Left Damaged)) $ do
    size <- hFileSize file
    hSeek file AbsoluteSeek 0
    header <- ByteString.hGet file 100
    pure (validateHeader size header)

{- | Compare the length of the file with the size and the number of its pages in the header.
SQLite reads missing bytes at the end as zeros, and doesn’t notice them if they belong to a number or to free space.
-}
validateHeader :: Integer -> ByteString -> Either CopyError ()
validateHeader size header = do
    unless ("SQLite format 3\0" `ByteString.isPrefixOf` header && ByteString.length header == 100) (Left NotDatabase)
    unless (number 18 1 == 1 && number 19 1 == 1) (Left UnsupportedJournal)
    unless (size == pageSize * number 28 4) (Left WrongLength)
  where
    number offset count = ByteString.foldl' (\total byte -> total * 256 + toInteger byte) 0 . ByteString.take count . ByteString.drop offset $ header
    -- The size 65536 doesn’t fit into the two bytes of this field.
    pageSize = if number 16 2 == 1 then 65536 else number 16 2

-- | Let SQLite check the structure of each page that it reads, as it recommends for foreign files.
distrustPages :: Connection -> IO (Either CopyError ())
distrustPages connection = databaseCheck (Right () <$ SQL.execute_ connection "PRAGMA cell_size_check = ON")

checkVersion :: Connection -> IO (Either CopyError ())
checkVersion = fmap (first schemaError) . checkSchemaVersion

checkSchema :: Connection -> IO (Either CopyError ())
checkSchema = fmap (first schemaError) . checkSchemaObjects

schemaError :: Schema.SchemaError -> CopyError
schemaError = \case
    Schema.UnsupportedVersion -> UnsupportedVersion
    Schema.ForeignSchema -> ForeignSchema
    _ -> Damaged

------------------------------------------------------------------------
-- With the known schema
------------------------------------------------------------------------

checkIntegrity :: Connection -> IO (Either CopyError ())
checkIntegrity connection = databaseCheck $ do
    integrity <- SQL.query_ connection "PRAGMA main.integrity_check(1)"
    references <- SQL.query_ connection "PRAGMA main.foreign_key_check" :: IO [[SQLData]]
    pure (unless (integrity == [[SQLText "ok"]] && null references) (Left Damaged))

{- | Check that the entries of each index with repeated keys are in ascending order.
SQLite’s integrity check compares neighbors only in unique indexes and in tables.
In other indexes, it looks for each row close to the previous one, and so accepts a forged file in which an entry stands where no query finds it.
Such a file could hide a link from the owner’s list and from a revocation.
Each statement reads its index from the start to the end and doesn’t sort, because SQLite relies on the order of the index.
-}
checkIndexes :: Connection -> IO (Either CopyError ())
checkIndexes connection = databaseCheck $ do
    parents <- SQL.query_ connection "SELECT parent_id, rowid FROM main.capability INDEXED BY capability_parent ORDER BY parent_id, rowid" :: IO [(Maybe ByteString, Int64)]
    scopes <- SQL.query_ connection "SELECT scope_article_id, rowid FROM main.capability INDEXED BY capability_scope ORDER BY scope_article_id, rowid" :: IO [(Maybe ByteString, Int64)]
    tags <- SQL.query_ connection "SELECT CAST(tag AS BLOB), article_id FROM main.article_tag INDEXED BY article_tag_tag ORDER BY tag, article_id" :: IO [(ByteString, ByteString)]
    pure (unless (ascending parents && ascending scopes && ascending tags) (Left Damaged))
  where
    ascending entries = and (zipWith (<) entries (drop 1 entries))

checkOwner :: Connection -> IO (Either CopyError ())
checkOwner connection = databaseCheck $ do
    roots <- SQL.query_ connection "SELECT count(*) FROM main.capability WHERE parent_id IS NULL"
    contents <- SQL.query_ connection "SELECT (SELECT count(*) FROM main.capability) + (SELECT count(*) FROM main.article)"
    pure $ case (roots, contents) of
        ([[SQLInteger 1]], _) -> Right ()
        (_, [[SQLInteger 0]]) -> Left Deleted
        _ -> Left NoOwner

{- | Check that each grant is one level below its parent.
The schema limits the depth, so this also excludes grants below each other and longer chains, which SQLite could be unable to delete with their root.
-}
checkDepths :: Connection -> IO (Either CopyError ())
checkDepths connection = databaseCheck $ do
    misplaced <- SQL.query_ connection "SELECT count(*) FROM main.capability AS child JOIN main.capability AS parent ON parent.id = child.parent_id WHERE child.depth <> parent.depth + 1"
    pure (unless (misplaced == [[SQLInteger 0]]) (Left MisplacedGrant))

databaseCheck :: IO (Either CopyError ()) -> IO (Either CopyError ())
databaseCheck = handle (\(_ :: SQL.SQLError) -> pure (Left Damaged))
