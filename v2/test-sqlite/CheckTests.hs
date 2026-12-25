{- |
Module      : CheckTests
Description : Tests of the check that backup and restore share

The tests change a filled collection in one way each and compare the reason of the refusal.
They write most changes with SQL and turn off what would prevent them, such as the constraints or the protection of the schema table.
A trace of the statements shows that nothing reads a table of a file with a foreign schema.

'storedBackup' is a collection of schema version 1 that belongs to the source code.
Its test fails when the schema changes, and says what to do.
-}
module CheckTests (checkTests, filledCollection) where

import Control.Exception (bracket_)
import Control.Monad (forM, forM_, unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.Functor (void)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Word (Word8)
import Database.SQLite.Simple (Connection (..), Only (..), SQLData)
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3.Direct qualified as Direct
import Eselsohr.Article
import Eselsohr.Capability (GrantSnapshot (..), Scope (..))
import Eselsohr.Id (CollectionId, parseArticleId)
import Eselsohr.Store.SQLite.Check
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Create (createCollectionWith)
import Eselsohr.Store.SQLite.Open (collectionPath, withExistingCollection, withExistingFile)
import Eselsohr.Store.SQLite.Schema (initializeSchema)
import Eselsohr.WebUrl (parseWebUrl)
import LinkTree (grantTree, identifierOf, later, otherArticle, storedGrants, withTreeFile)
import SqliteFixtures
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO (IOMode (..), withBinaryFile)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

checkTests :: TestTree
checkTests = testGroup "Check of a copy" [acceptedTests, headerTests, schemaTests, contentTests, indexTests, orderTests]

------------------------------------------------------------------------
-- Accepted files
------------------------------------------------------------------------

acceptedTests :: TestTree
acceptedTests =
    testGroup
        "Accepted files"
        [ testCase "a new collection" . withDirectory $ \_ root -> do
            createCollectionWith root otherCollection rootFixture{storedGrant = (storedGrant rootFixture){grantScope = WholeCollection otherCollection}} >>= (@?= Right ())
            check (collectionPath root otherCollection) >>= (@?= Right otherCollection)
        , testCase "a filled collection, which stays unchanged" . withFilled $ \path -> do
            before <- ByteString.readFile path
            check path >>= (@?= Right collection)
            ByteString.readFile path >>= assertSame before
        , accepted "a collection with free pages" ["DELETE FROM article WHERE title LIKE 'Article%'"]
        , accepted "a collection whose definitions have another order" ["VACUUM"]
        , accepted "a collection with the largest pages" ["PRAGMA page_size = 65536", "VACUUM"]
        , testCase "the stored backup of version 1" $ do
            exists <- doesFileExist storedBackup
            unless exists $ do
                filledCollection >>= ByteString.writeFile storedBackup
                assertFailure (storedBackup <> " was missing and is written again. Commit it, and repeat the tests.")

            withDirectory $ \_ root -> do
                let path = collectionPath root collection
                ByteString.readFile storedBackup >>= ByteString.writeFile path

                result <- check path
                unless (result == Right collection) . assertFailure $
                    "The stored backup is refused (" <> show result <> "). If the schema changed, read the overview of Eselsohr.Store.SQLite.Schema first. While version 1 may still change, delete " <> storedBackup <> " and repeat the tests, which write it again."

                stored <- requireRight =<< withExistingCollection root collection (\connection -> (,) <$> storedArticles connection <*> storedGrants connection)
                assertSame ([articleFixture, otherArticle] <> longArticles, toList grantTree) stored
        ]
  where
    accepted name changes = testCase name . withFilled $ \path -> do
        change changes path
        check path >>= (@?= Right collection)

-- | The path from the directory of the package, where Cabal starts the tests.
storedBackup :: FilePath
storedBackup = "test-sqlite" </> "backup-1.sqlite"

------------------------------------------------------------------------
-- Header
------------------------------------------------------------------------

headerTests :: TestTree
headerTests =
    testGroup
        "Header"
        [ testCase "missing bytes at the end" $ do
            bytes <- filledCollection
            forM_ [1 .. 12] $ \missing -> assertRefused WrongLength (ByteString.dropEnd missing bytes)
        , testCase "a file that ends at any page" $ do
            bytes <- filledCollection
            assertRefused NotDatabase ByteString.empty
            forM_ [4096, 8192 .. ByteString.length bytes - 4096] $ \size -> assertRefused WrongLength (ByteString.take size bytes)
        , testCase "two backups in one file" $ do
            bytes <- filledCollection
            assertRefused WrongLength (bytes <> bytes)
        , testCase "a file that ends within the header, and another kind of file" $ do
            bytes <- filledCollection
            mapM_ (assertRefused NotDatabase) [ByteString.take 99 bytes, "S" <> bytes, ByteString.replicate 4096 0]
        , refused "a write-ahead log" UnsupportedJournal ["PRAGMA journal_mode = WAL"]
        , testCase "a write-ahead log only for writing or only for reading" $ do
            bytes <- filledCollection
            forM_ [18, 19] $ \offset -> assertRefused UnsupportedJournal (replaceAt offset [2] bytes)
        , testCase "a page size that SQLite doesn’t know, with a fitting length" $ do
            bytes <- replaceAt 28 [0, 0, 0, 40] . replaceAt 16 [0, 3] . ByteString.take 120 <$> filledCollection
            assertRefused Damaged bytes
        ]

------------------------------------------------------------------------
-- Schema
------------------------------------------------------------------------

schemaTests :: TestTree
schemaTests =
    testGroup
        "Schema"
        [ refused "version 0" UnsupportedVersion ["PRAGMA user_version = 0"]
        , refused "version 2 with another table" UnsupportedVersion ["PRAGMA user_version = 2", "CREATE TABLE additional (id INTEGER)"]
        , refused "a view in place of a table" ForeignSchema viewForArticles
        , refused "another view" ForeignSchema ["CREATE VIEW additional AS SELECT * FROM article"]
        , refused "a trigger" ForeignSchema ["CREATE TRIGGER additional AFTER INSERT ON article BEGIN DELETE FROM capability; END"]
        , refused "another table" ForeignSchema ["CREATE TABLE additional (id INTEGER)"]
        , refused "statistics for the query planner" ForeignSchema ["ANALYZE"]
        , refused "another index" ForeignSchema ["CREATE INDEX additional ON article(title)"]
        , refused "a missing index" ForeignSchema ["DROP INDEX article_tag_tag"]
        , refused "a virtual table" ForeignSchema ["PRAGMA writable_schema = ON", "INSERT INTO sqlite_schema VALUES ('table', 'additional', 'additional', 0, 'CREATE VIRTUAL TABLE additional USING unknown(id)')"]
        , refused "another constraint in the same table" ForeignSchema ["PRAGMA writable_schema = ON", "UPDATE sqlite_schema SET sql = replace(sql, 'length(title) > 0', 'length(title) > 1') WHERE name = 'article'"]
        , refused "another spelling of the same table" ForeignSchema ["PRAGMA writable_schema = ON", "UPDATE sqlite_schema SET sql = sql || ' ' WHERE name = 'article'"]
        , refused "a repeated definition of an index" ForeignSchema ["PRAGMA writable_schema = ON", "INSERT INTO sqlite_schema SELECT * FROM sqlite_schema WHERE name = 'sqlite_autoindex_article_1'"]
        , refused "a repeated definition of a table" Damaged ["PRAGMA writable_schema = ON", "INSERT INTO sqlite_schema SELECT * FROM sqlite_schema WHERE name = 'article'"]
        , refused
            "a view with the name of the schema table"
            Damaged
            [ "CREATE VIEW additional AS SELECT 'table' AS type, 'article' AS name, 'article' AS tbl_name, NULL AS sql"
            , "PRAGMA writable_schema = ON"
            , "UPDATE sqlite_schema SET name = 'sqlite_schema', tbl_name = 'sqlite_schema', sql = replace(sql, 'VIEW additional', 'VIEW sqlite_schema') WHERE name = 'additional'"
            ]
        , testCase "another text encoding" . withEmptyDatabase $ \path _ connection -> do
            SQL.execute_ connection "PRAGMA encoding = 'UTF-16le'"
            initializeSchema connection collection >>= (@?= Right ())
            insertGrant connection collection rootFixture
            check path >>= (@?= Left ForeignSchema)
        ]

-- | Another table takes over the rows, so that the view shows the same articles.
viewForArticles :: [SQL.Query]
viewForArticles = ["CREATE TABLE hidden AS SELECT * FROM article", "DROP TABLE article", "CREATE VIEW article AS SELECT * FROM hidden"]

------------------------------------------------------------------------
-- Contents
------------------------------------------------------------------------

contentTests :: TestTree
contentTests =
    testGroup
        "Contents"
        [ refused "no identity" InvalidIdentity ["DELETE FROM collection_meta"]
        , refused "a second identity" InvalidIdentity ["PRAGMA ignore_check_constraints = ON", "INSERT INTO collection_meta VALUES (2, zeroblob(16))"]
        , refused "an identity that is no identifier" InvalidIdentity ["UPDATE collection_meta SET collection_id = zeroblob(16)"]
        , testCase "a damaged page of each table and index" . withFilled $ \path -> do
            roots <- SQL.withConnection path (`SQL.query_` "SELECT name, rootpage FROM sqlite_schema") :: IO [(Text, Int)]
            bytes <- ByteString.readFile path
            results <- forM roots $ \(name, page) -> do
                -- The end of a page belongs to its first row or key.
                (name,) <$> checkBytes (replaceAt (page * 4096 - 1) [0xff] bytes)
            results @?= [(name, Left Damaged) | (name, _) <- roots]
        , refused "a row that violates a constraint" Damaged ["PRAGMA ignore_check_constraints = ON", "UPDATE article SET state = 'other'"]
        , refused "a tag without its article" Damaged ["INSERT INTO article_tag VALUES (zeroblob(16), 'haskell')"]
        , refused "neither a grant nor an article, as after the deletion by the owner" Deleted ["DELETE FROM capability_permission", "DELETE FROM capability", "DELETE FROM article_tag", "DELETE FROM article"]
        , refused "a damaged file without grants and articles" Damaged ["DELETE FROM capability_permission", "DELETE FROM capability", "DELETE FROM article_tag", "DELETE FROM article", "INSERT INTO article_tag VALUES (zeroblob(16), 'haskell')"]
        , refused "articles without a grant" NoOwner ["DELETE FROM capability_permission", "DELETE FROM capability"]
        , refused "grants without a root" NoOwner ["DELETE FROM capability_permission WHERE capability_id = (SELECT id FROM capability WHERE parent_id IS NULL)", "DELETE FROM capability WHERE parent_id IS NULL", "UPDATE capability SET parent_id = (SELECT id FROM capability AS other WHERE other.id <> capability.id)"]
        , refused "a link that says it is deeper than it is" MisplacedGrant ["UPDATE capability SET depth = 4 WHERE depth = 2 AND id NOT IN (SELECT parent_id FROM capability WHERE parent_id IS NOT NULL)"]
        , refused "a link that says it is as deep as the one it comes from" MisplacedGrant ["UPDATE capability SET depth = 1 WHERE depth = 2"]
        , refused "links below each other" MisplacedGrant ["UPDATE capability SET parent_id = CASE id WHEN (SELECT min(id) FROM capability WHERE parent_id IS NOT NULL) THEN (SELECT max(id) FROM capability WHERE parent_id IS NOT NULL) ELSE (SELECT min(id) FROM capability WHERE parent_id IS NOT NULL) END WHERE parent_id IS NOT NULL"]
        ]

------------------------------------------------------------------------
-- Order of an index
------------------------------------------------------------------------

indexTests :: TestTree
indexTests =
    testGroup
        "Order of an index"
        [ misplaced
            "a grant that is missing below its parent"
            (insertion "capability" "unhex(printf('f%031x', n)), unhex(printf('%064x', n)), key, NULL, 0, 1, NULL")
            (grantBytes 1, ByteString.replicate 16 0xee, "\xf0" <> ByteString.replicate 14 0 <> "\1", grantBytes 3)
        , misplaced
            "a grant that is missing for its article"
            (insertion "capability" "unhex(printf('f%031x', n)), unhex(printf('%064x', n)), (SELECT id FROM capability WHERE parent_id IS NULL), key, 0, 1, NULL")
            (articleBytes "104", articleBytes "10f", articleBytes "112", articleBytes "002")
        , -- The misplaced tag is the only one of its article, so that the table stays in order.
          misplaced
            "an article that is missing for its tag"
            (insertion "article_tag" "(SELECT id FROM article WHERE rowid = max(1, n - 998)), CAST(key AS TEXT) || n")
            ("m", "y-old", "z", "a-new")
        , testCase "the check reads every index with repeated keys" . withFilled $ \path -> do
            indexes <- SQL.withConnection path (`SQL.query_` "SELECT indexes.name FROM sqlite_schema AS tables, pragma_index_list(tables.name) AS indexes WHERE tables.type = 'table' AND NOT indexes.\"unique\"")
            trace <- statements path
            assertBool "no index has repeated keys" (not (null indexes))
            [index | Only index <- indexes, not (any (("INDEXED BY " <> index <> " ") `Text.isInfixOf`) trace)] @?= []
        ]
  where
    insertion table columns = "WITH RECURSIVE numbered(n, last, key) AS (VALUES (?, ?, ?) UNION ALL SELECT n + 1, last, key FROM numbered WHERE n < last) INSERT INTO " <> table <> " SELECT " <> columns <> " FROM numbered"
    grantBytes = valid . toCapabilityBytes . identifierOf
    articleBytes digits = valid (toArticleBytes (valid (parseArticleId ("123e4567-e89b-42d3-a456-426614174" <> digits))))

{- | Refuse an index in which an entry stands behind greater ones.
The statement stores rows with the same key, numbered from its first parameter to its second.
The keys belong to the rows before the entry, to the entry while it has its right place, to the row after it, and to the entry when it is misplaced.

SQLite’s integrity check looks for each row of the table in the index, and stays on the last page of the index if the first key there isn’t greater than the wanted one.
If the misplaced entry is this first key, the check finds it, but a search from the root doesn’t.
Among many numbers of rows before the entry, some put it there.
-}
misplaced :: String -> SQL.Query -> (ByteString, ByteString, ByteString, ByteString) -> TestTree
misplaced name statement (before, old, after, new) = testCase name $ do
    filled <- filledCollection
    results <- forM [1 .. 40] $ \count -> withDirectory $ \directory _ -> do
        let path = directory </> "copy.sqlite"
        ByteString.writeFile path filled
        SQL.withConnection path $ \connection -> do
            -- Otherwise, this waits hundreds of times for the disk.
            mapM_ (SQL.execute_ connection) ["PRAGMA synchronous = OFF", "PRAGMA page_size = 512", "VACUUM"]
            SQL.withTransaction connection $ do
                forM_ [(1, count, before), (1000, 1000, after), (1001, 1001, old)] $ \(start, end, key) ->
                    SQL.execute connection statement (start :: Int, end :: Int, key)
                SQL.execute_ connection "REINDEX"
        ByteString.readFile path >>= ByteString.writeFile path . replaceAll old new

        integrity <- SQL.withConnection path (`SQL.query_` "PRAGMA integrity_check(1)") :: IO [Only Text]
        result <- check path
        pure (count, integrity == [Only "ok"], result)
    assertBool "SQLite’s integrity check notices all of them" (or [unnoticed | (_, unnoticed, _) <- results])
    [(count, result) | (count, _, result) <- results, result /= Left Damaged] @?= []

replaceAll :: ByteString -> ByteString -> ByteString -> ByteString
replaceAll old new bytes = case ByteString.breakSubstring old bytes of
    (start, rest)
        | ByteString.null rest -> start
        | otherwise -> start <> new <> replaceAll old new (ByteString.drop (ByteString.length old) rest)

------------------------------------------------------------------------
-- Order
------------------------------------------------------------------------

orderTests :: TestTree
orderTests =
    testGroup
        "Order"
        [ testCase "a foreign schema stops the check before it reads a table" $ do
            -- An accepted file shows that the trace contains each of them.
            readsAfter [] >>= (@?= readsOfTables)
            readsAfter ["PRAGMA user_version = 2"] >>= (@?= [])
            readsAfter viewForArticles >>= (@?= [])
        , testCase "SQLite checks the structure of pages from the start" . withFilled $ \path -> do
            trace <- statements path
            take 1 trace @?= ["PRAGMA cell_size_check = ON"]
        ]
  where
    readsOfTables = ["collection_meta", "integrity_check", "foreign_key_check", "FROM main.capability"] :: [Text]
    readsAfter changes = withFilled $ \path -> do
        change changes path
        trace <- statements path
        pure [text | text <- readsOfTables, any (text `Text.isInfixOf`) trace]

-- | The SQL that a check runs, also inside of SQLite, from the first statement to the last.
statements :: FilePath -> IO [Text]
statements path = do
    trace <- newIORef []
    withBinaryFile path ReadMode $ \file -> do
        result <- withExistingFile path $ \connection -> do
            let database = connectionHandle connection
                record (Direct.Utf8 statement) = modifyIORef' trace (decodeUtf8 statement :)
            bracket_ (Direct.setTrace database (Just record)) (Direct.setTrace database Nothing) (checkCopy file connection)
        void (requireRight result)
    reverse <$> readIORef trace

------------------------------------------------------------------------
-- Changed collections
------------------------------------------------------------------------

refused :: String -> CopyError -> [SQL.Query] -> TestTree
refused name reason changes = testCase name . withFilled $ \path -> do
    change changes path
    check path >>= (@?= Left reason)

-- | Run statements one after the other, without foreign keys, and close the file.
change :: [SQL.Query] -> FilePath -> IO ()
change changes path = SQL.withConnection path $ \connection -> forM_ changes $ \statement ->
    SQL.query_ connection statement :: IO [[SQLData]]

check :: FilePath -> IO (Either CopyError CollectionId)
check path = withBinaryFile path ReadMode $ \file -> do
    -- The check doesn’t depend on the position of the handle.
    void (ByteString.hGet file 1)
    withExistingFile path (checkCopy file) >>= requireRight

checkBytes :: ByteString -> IO (Either CopyError CollectionId)
checkBytes bytes = withDirectory $ \directory _ -> do
    let path = directory </> "copy.sqlite"
    ByteString.writeFile path bytes
    check path

assertRefused :: CopyError -> ByteString -> Assertion
assertRefused reason bytes = checkBytes bytes >>= (@?= Left reason)

-- | A file with a 'filledCollection'.
withFilled :: (FilePath -> IO a) -> IO a
withFilled use = withDirectory $ \directory _ -> do
    let path = directory </> "copy.sqlite"
    filledCollection >>= ByteString.writeFile path
    use path

-- | The bytes of a collection with every kind of grant and several pages of articles, whose last page belongs to an article.
filledCollection :: IO ByteString
filledCollection = withTreeFile $ \path connection -> do
    SQL.withTransaction connection (mapM_ (insertArticle connection) longArticles)
    ByteString.readFile path

replaceAt :: Int -> [Word8] -> ByteString -> ByteString
replaceAt offset new bytes = ByteString.take offset bytes <> ByteString.pack new <> ByteString.drop (offset + length new) bytes

-- | Articles in the order of 'storedArticles', after the two of 'withTreeFile'.
longArticles :: [StoredArticle]
longArticles =
    [ StoredArticle (setReadState state (newArticle identifier title url (later (toInteger number)))) (toInteger number)
    | (number, state) <- zip [1 .. 12 :: Int] (cycle [Unread, Read])
    , let digits = Text.justifyRight 2 '0' (Text.show number)
          identifier = valid (parseArticleId ("123e4567-e89b-42d3-a456-4266141741" <> digits))
          title = valid (mkTitle ("Article " <> digits <> Text.replicate 200 " é"))
          url = valid (parseWebUrl ("https://example.com/" <> digits))
    ]

storedArticles :: Connection -> IO [StoredArticle]
storedArticles connection = SQL.query_ connection (selectArticles <> " ORDER BY rowid") >>= mapM (requireRight . fromArticleRow)
