{- |
Module      : SchemaTests
Description : Schema installation and constraint tests
-}
module SchemaTests (schemaTests) where

import Control.Exception (try)
import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple (Only (..))
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3 qualified as SQLite
import Eselsohr.Article (Article (..))
import Eselsohr.Id (CollectionId, parseArticleId)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Open
import Eselsohr.Store.SQLite.Schema
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

------------------------------------------------------------------------
-- Schema
------------------------------------------------------------------------

schemaTests :: TestTree
schemaTests =
    testGroup
        "Schema"
        [ testCase "initialize once, preserve the identity, and create no grants" . withEmptyDatabase $ \_ root connection -> do
            install connection collection >>= (@?= Right ())
            checkSchemaVersion connection >>= (@?= Right ())
            SQL.query_ connection "SELECT name FROM sqlite_schema WHERE type = 'table' ORDER BY name" >>= (@?= map Only (["article", "article_tag", "capability", "capability_permission", "collection_meta"] :: [Text]))
            SQL.query_ connection "SELECT collection_id FROM collection_meta" >>= (@?= [Only collectionBytes])
            SQL.query_ connection "SELECT count(*) FROM capability" >>= (@?= [Only (0 :: Int)])

            install connection otherCollection >>= (@?= Left NonEmptyDatabase)
            withExistingCollection root collection (\_ -> pure ()) >>= (@?= Right ())
        , testCase "installation outside a transaction changes nothing" . withEmptyDatabase $ \_ _ connection -> do
            installSchema connection collection >>= (@?= Left NoTransaction)
            assertEmpty connection
        , testCase "an existing object is preserved" . withEmptyDatabase $ \_ _ connection -> do
            SQL.execute_ connection "CREATE TABLE sqliteXexisting (value TEXT)"
            SQL.execute_ connection "INSERT INTO sqliteXexisting VALUES ('keep')"

            install connection collection >>= (@?= Left NonEmptyDatabase)
            SQL.query_ connection "SELECT name FROM sqlite_schema" >>= (@?= [Only ("sqliteXexisting" :: Text)])
            SQL.query_ connection "SELECT value FROM sqliteXexisting" >>= (@?= [Only ("keep" :: Text)])
        , testCase "nonzero versions reject initialization of an otherwise empty database" . withEmptyDatabase $ \_ _ connection -> do
            forM_ [-1, 1, 2, 2147483647 :: Int64] $ \version -> do
                setVersion connection version
                install connection collection >>= (@?= Left NonEmptyDatabase)
                SQL.query_ connection "PRAGMA user_version" >>= (@?= [Only version])
                SQL.query_ connection "SELECT count(*) FROM sqlite_schema" >>= (@?= [Only (0 :: Int)])
        , testCase "unsupported collection versions never reach the callback or change the file" . withEmptyDatabase $ \path root connection -> do
            createSchema connection collection
            forM_ [0, -1, 2, 2147483647] $ \version -> do
                setVersion connection version
                before <- ByteString.readFile path

                withExistingCollection root collection unexpectedCallback >>= (@?= Left UnsupportedSchema)
                ByteString.readFile path >>= (@?= before)

            setVersion connection 1
            withExistingCollection root collection (\_ -> pure ()) >>= (@?= Right ())
        , constraintTests
        ]

------------------------------------------------------------------------
-- Constraints
------------------------------------------------------------------------

constraintTests :: TestTree
constraintTests =
    testGroup
        "Constraints"
        [ testCase "revision defaults to zero and foreign key check is clean" . withDatabase $ \connection -> do
            row <- requireRight (toArticleRow articleFixture)
            SQL.execute connection "INSERT INTO article (id, title, title_folded, url, state, created_at) VALUES (?, ?, ?, ?, ?, ?)" (rowArticleId row, rowTitle row, rowTitle row, rowUrl row, rowState row, rowCreatedAt row)
            SQL.query_ connection "SELECT revision FROM article" >>= (@?= [Only (0 :: Int)])
            insertGrant connection collection rootFixture
            insertGrant connection collection childFixture
            SQL.query_ connection "PRAGMA foreign_key_check" >>= (@?= ([] :: [[SQL.SQLData]]))
        , testCase "article keys, lengths, enums, nulls, and revision bounds" . withDatabase $ \connection -> do
            insertArticle connection articleFixture
            assertConstraint (insertArticle connection articleFixture)
            forM_
                [ "UPDATE article SET id = x'00'"
                , "UPDATE article SET id = NULL"
                , "UPDATE article SET title = ''"
                , "UPDATE article SET title_folded = ''"
                , "UPDATE article SET title_folded = NULL"
                , "UPDATE article SET url = ''"
                , "UPDATE article SET state = 'other'"
                , "UPDATE article SET created_at = NULL"
                , "UPDATE article SET revision = -1"
                , "UPDATE article SET revision = 9223372036854775808"
                ]
                $ assertConstraint . SQL.execute_ connection
        , testCase "a deletion finds the grants that go with it through indexes" . withDatabase $ \connection -> do
            let plan target = map (\(_, _, _, step) -> step) <$> (SQL.query_ connection ("EXPLAIN QUERY PLAN DELETE FROM " <> target <> " WHERE id = x'00'") :: IO [(Int, Int, Int, Text)])
                scans target = filter ("SCAN" `Text.isPrefixOf`) <$> plan target
            scans "article" >>= (@?= [])
            scans "capability" >>= (@?= [])

            -- The plan contains the lookups of the foreign keys, so without the indexes it scans the grants.
            mapM_ (SQL.execute_ connection) ["DROP INDEX capability_parent", "DROP INDEX capability_scope"]
            scans "article" >>= (@?= ["SCAN capability"])
            scans "capability" >>= (@?= ["SCAN capability"])
        , testCase "a tag leads to its articles through an index" . withDatabase $ \connection -> do
            plan <- SQL.query_ connection "EXPLAIN QUERY PLAN SELECT article_id FROM article_tag WHERE tag = 'haskell'" :: IO [(Int, Int, Int, Text)]
            [step | (_, _, _, step) <- plan] @?= ["SEARCH article_tag USING COVERING INDEX article_tag_tag (tag=?)"]
        , testCase "the URL index allows one article per stored URL" . withDatabase $ \connection -> do
            insertArticle connection articleFixture
            other <- requireRight (parseArticleId "123e4567-e89b-42d3-a456-426614174009")
            assertConstraint (insertArticle connection articleFixture{storedArticle = (storedArticle articleFixture){articleId = other}})
        , testCase "tag rows reject duplicates, separators, empty and missing texts, and missing articles" . withDatabase $ \connection -> do
            insertArticle connection articleFixture
            forM_
                [ "INSERT INTO article_tag SELECT article_id, tag FROM article_tag LIMIT 1"
                , "INSERT INTO article_tag SELECT id, 'one, two' FROM article"
                , "INSERT INTO article_tag SELECT id, '' FROM article"
                , "INSERT INTO article_tag SELECT id, NULL FROM article"
                , "INSERT INTO article_tag VALUES (randomblob(16), 'haskell')"
                ]
                $ assertConstraint . SQL.execute_ connection
        , testCase "grant keys, digests, roots, deadlines, depths, and parent relationships" . withDatabase $ \connection -> do
            insertArticle connection articleFixture
            insertGrant connection collection rootFixture
            assertConstraint (insertGrant connection collection rootFixture)
            assertConstraint (SQL.execute_ connection "INSERT INTO capability SELECT randomblob(16), randomblob(32), NULL, NULL, NULL, 0, NULL, NULL, NULL FROM capability")
            insertGrant connection collection childFixture
            forM_
                [ "UPDATE capability SET id = x'00' WHERE parent_id IS NOT NULL"
                , "UPDATE capability SET token_hash = x'00'"
                , "UPDATE capability SET token_hash = NULL"
                , "UPDATE capability SET token_hash = (SELECT token_hash FROM capability WHERE parent_id IS NULL) WHERE parent_id IS NOT NULL"
                , "UPDATE capability SET parent_id = id WHERE parent_id IS NOT NULL"
                , "UPDATE capability SET parent_id = randomblob(16) WHERE parent_id IS NOT NULL"
                , "UPDATE capability SET scope_article_id = randomblob(16) WHERE parent_id IS NOT NULL"
                , "UPDATE capability SET expires_at = 0 WHERE parent_id IS NULL"
                , "UPDATE capability SET scope_article_id = (SELECT id FROM article) WHERE parent_id IS NULL"
                , "UPDATE capability SET depth = 1 WHERE parent_id IS NULL"
                , "UPDATE capability SET expires_at = NULL WHERE parent_id IS NOT NULL"
                , "UPDATE capability SET depth = 0 WHERE parent_id IS NOT NULL"
                , "UPDATE capability SET depth = 5 WHERE parent_id IS NOT NULL"
                , "UPDATE capability SET one_time = 'other' WHERE parent_id IS NOT NULL"
                , "UPDATE capability SET one_time = 'unopened' WHERE parent_id IS NULL"
                , "UPDATE capability SET one_time = 'opened' WHERE parent_id IS NULL"
                , "UPDATE capability SET additions_left = -1 WHERE parent_id IS NOT NULL"
                , "UPDATE capability SET additions_left = 1 WHERE parent_id IS NULL"
                ]
                $ assertConstraint . SQL.execute_ connection
        , testCase "permission rows reject duplicates, unknown names, and missing grants" . withDatabase $ \connection -> do
            insertGrant connection collection rootFixture
            forM_
                [ "INSERT INTO capability_permission SELECT capability_id, permission FROM capability_permission LIMIT 1"
                , "INSERT INTO capability_permission SELECT id, 'unknown' FROM capability"
                , "INSERT INTO capability_permission VALUES (randomblob(16), 'read')"
                ]
                $ assertConstraint . SQL.execute_ connection
        , testCase "article deletion cascades through scoped descendants and permissions" . withDatabase $ \connection -> do
            insertArticle connection articleFixture
            insertGrant connection collection rootFixture
            insertGrant connection collection childFixture
            SQL.execute_ connection "INSERT INTO capability SELECT randomblob(16), randomblob(32), id, scope_article_id, expires_at, 2, NULL, NULL, NULL FROM capability WHERE parent_id IS NOT NULL"
            SQL.execute_ connection "INSERT INTO capability_permission SELECT id, 'read' FROM capability WHERE depth = 2"

            SQL.execute_ connection "DELETE FROM article"
            SQL.query_ connection "SELECT depth FROM capability" >>= (@?= [Only (0 :: Int)])
            SQL.query_ connection "SELECT count(*) FROM article_tag" >>= (@?= [Only (0 :: Int)])
            SQL.query_ connection "SELECT count(*) FROM capability_permission" >>= (@?= [Only (9 :: Int)])

            SQL.execute_ connection "DELETE FROM capability"
            SQL.query_ connection "SELECT count(*) FROM capability_permission" >>= (@?= [Only (0 :: Int)])
        ]

------------------------------------------------------------------------
-- Fixtures and database checks
------------------------------------------------------------------------

-- | Commit whatever the installation left behind, so that a rejected one must not have changed anything itself.
install :: Connection -> CollectionId -> IO (Either SchemaError ())
install connection = SQL.withImmediateTransaction connection . installSchema connection

assertConstraint :: IO () -> Assertion
assertConstraint action = do
    result <- try @SQL.SQLError action
    case result of
        Left err -> SQL.sqlError err @?= SQLite.ErrorConstraint
        Right () -> assertFailure "constraint accepted invalid input"

setVersion :: Connection -> Int64 -> IO ()
setVersion connection version = SQL.execute_ connection . SQL.Query $ "PRAGMA user_version = " <> Text.pack (show version)
