{-# LANGUAGE MultilineStrings #-}

{- |
Module      : Eselsohr.Store.SQLite.Schema
Description : Installing and checking the schema of a collection

'installSchema' stores the schema, the identity, and the version in a transaction of the caller, so that a collection never exists without its owner grant.

Two unique indexes allow one root grant per collection and one article per stored URL.
Two others find the children of a grant and the grants scoped to an article, which SQLite looks for whenever it deletes one of them, and the last one leads from a tag to its articles.

As long as nobody depends on stored collections, the tables may change without a new version or a migration, and earlier collections and backups have to be made again.
Once somebody does, version 1 stays as it is, down to its indexes, and every change needs version 2 and a migration.
A backup of version 1 belongs to the tests, as @test-sqlite\/backup-1.sqlite@, so that no change goes unnoticed.
-}
module Eselsohr.Store.SQLite.Schema
    ( -- * Schema installation
      installSchema

      -- * Schema checks
    , hasKnownVersion
    , hasKnownObjects
    ) where

import Control.Monad (when)
import Data.Int (Int64)
import Data.Text qualified as Text
import Database.SQLite.Simple (Connection, Only (..), SQLData)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.SQLite.Codec (catchConversionErrors, toCollectionBytes)

------------------------------------------------------------------------
-- Schema installation
------------------------------------------------------------------------

{- | Install version 1 without an owner grant, or change nothing and return 'False' if the database isn’t empty.
SQL exceptions propagate, so the caller’s transaction decides how they end it.
-}
installSchema :: Connection -> CollectionId -> IO Bool
installSchema connection collection = do
    version <- SQL.query_ connection "PRAGMA main.user_version" :: IO [Only Int64]
    objects <- SQL.query_ connection "SELECT name FROM main.sqlite_schema WHERE name NOT GLOB 'sqlite_*' LIMIT 1" :: IO [[SQLData]]
    let empty = version == [Only 0] && null objects
    when empty $ do
        mapM_ (SQL.execute_ connection) schema
        SQL.execute connection "INSERT INTO collection_meta (singleton, collection_id) VALUES (1, ?)" (Only (toCollectionBytes collection))
        SQL.execute_ connection "PRAGMA main.user_version = 1"
    pure empty

------------------------------------------------------------------------
-- Schema checks
------------------------------------------------------------------------

-- | This is all that opening a collection asks of the schema.
hasKnownVersion :: Connection -> IO Bool
hasKnownVersion connection = (== [Only (1 :: Int64)]) <$> SQL.query_ connection "PRAGMA main.user_version"

{- | Compare the text encoding and everything that the database defines, down to the text of the SQL, with a new collection in memory.
This parses the stored SQL but reads no table and runs no view, trigger, or virtual table.
-}
hasKnownObjects :: Connection -> IO Bool
hasKnownObjects connection = do
    expected <- SQL.withConnection ":memory:" $ \new -> mapM_ (SQL.execute_ new) schema >> readObjects new
    stored <- catchConversionErrors (readObjects connection)
    pure (stored == Right expected)

-- | The text encoding, in which SQLite also sorts, and the objects in an order that doesn’t depend on when they were created.
readObjects :: Connection -> IO ([[SQLData]], [[SQLData]])
readObjects connection = do
    encoding <- SQL.query_ connection "PRAGMA main.encoding"
    objects <- SQL.query_ connection "SELECT type, name, tbl_name, sql FROM main.sqlite_schema ORDER BY type, name, tbl_name, sql"
    pure (encoding, objects)

------------------------------------------------------------------------
-- SQL schema
------------------------------------------------------------------------

-- | SQLite stores the text of each statement, and 'hasKnownObjects' compares it, so the lines here are joined to the single one that every collection has.
schema :: [SQL.Query]
schema =
    map
        (SQL.Query . Text.unwords . map Text.strip . Text.lines)
        [ "CREATE TABLE collection_meta (singleton INTEGER PRIMARY KEY CHECK (singleton = 1), collection_id BLOB NOT NULL UNIQUE CHECK (length(collection_id) = 16)) STRICT"
        , """
          CREATE TABLE article (id BLOB PRIMARY KEY CHECK (length(id) = 16),
            title TEXT NOT NULL CHECK (length(title) > 0),
            title_folded TEXT NOT NULL CHECK (length(title_folded) > 0),
            url TEXT NOT NULL CHECK (length(url) > 0),
            state TEXT NOT NULL CHECK (state IN ('unread', 'read')),
            created_at INTEGER NOT NULL,
            revision INTEGER NOT NULL DEFAULT 0 CHECK (revision >= 0)) STRICT
          """
        , """
          CREATE TABLE capability (id BLOB PRIMARY KEY CHECK (length(id) = 16),
            token_hash BLOB NOT NULL UNIQUE CHECK (length(token_hash) = 32),
            parent_id BLOB REFERENCES capability(id) ON DELETE CASCADE,
            scope_article_id BLOB REFERENCES article(id) ON DELETE CASCADE,
            expires_at INTEGER,
            depth INTEGER NOT NULL CHECK (depth BETWEEN 0 AND 4),
            petname TEXT,
            one_time TEXT CHECK (one_time IN ('unopened', 'opened')),
            additions_left INTEGER CHECK (additions_left >= 0),
            CHECK (parent_id IS NULL OR parent_id <> id),
            CHECK ((parent_id IS NULL AND depth = 0 AND expires_at IS NULL AND scope_article_id IS NULL AND one_time IS NULL AND additions_left IS NULL)
              OR (parent_id IS NOT NULL AND depth > 0 AND expires_at IS NOT NULL))) STRICT
          """
        , "CREATE UNIQUE INDEX one_root ON capability((1)) WHERE parent_id IS NULL"
        , "CREATE INDEX capability_parent ON capability(parent_id)"
        , "CREATE INDEX capability_scope ON capability(scope_article_id)"
        , "CREATE UNIQUE INDEX article_url ON article(url)"
        , """
          CREATE TABLE article_tag (article_id BLOB NOT NULL REFERENCES article(id) ON DELETE CASCADE,
            tag TEXT NOT NULL CHECK (length(tag) > 0 AND instr(tag, ',') = 0),
            PRIMARY KEY (article_id, tag)) STRICT, WITHOUT ROWID
          """
        , "CREATE INDEX article_tag_tag ON article_tag(tag)"
        , """
          CREATE TABLE capability_permission (capability_id BLOB NOT NULL REFERENCES capability(id) ON DELETE CASCADE,
            permission TEXT NOT NULL CHECK (permission IN ('read', 'add', 'title', 'tags', 'state', 'delete', 'delegate', 'inspect', 'revoke')),
            PRIMARY KEY (capability_id, permission)) STRICT
          """
        ]
