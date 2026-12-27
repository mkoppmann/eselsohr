{- |
Module      : BindingTests
Description : Tests for the typed access to SQLite
-}
module BindingTests (bindingTests) where

import Control.Concurrent (ThreadId, forkIO, killThread, newEmptyMVar, putMVar, takeMVar, withMVar, yield)
import Control.Exception (SomeException, bracket, throw, throwIO, try)
import Control.Monad (forM_, forever, replicateM, replicateM_, unless, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Eselsohr.SQLite
import Eselsohr.SQLite.Foreign (Connection (..))
import GHC.Conc (BlockReason (..), ThreadStatus (..), threadStatus)
import SqliteFixtures (CallbackFailure (..), assertLeft, constraintViolated)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

bindingTests :: TestTree
bindingTests = testGroup "Bindings" [valueTests, statementTests, connectionTests]

------------------------------------------------------------------------
-- Values
------------------------------------------------------------------------

valueTests :: TestTree
valueTests =
    testGroup
        "Values"
        [ testCase "each value returns unchanged and with its type" . withMemory $ \connection ->
            forM_ values $ \(value, name) ->
                query connection "SELECT ?1, typeof(?1), CASE WHEN typeof(?1) IN ('text', 'blob') THEN length(CAST(?1 AS BLOB)) END" (Only value) >>= (@?= [[value, Text name, toValue (size value)]])
        , testCase "Haskell types keep their values" . withMemory $ \connection -> do
            let row = [toValue (minBound :: Int64), toValue (maxBound :: Int), toValue True, toValue (Nothing :: Maybe Text), toValue (Just "text" :: Maybe Text)]
            query connection "SELECT ?, ?, ?, ?, ?" row >>= (@?= [[Integer minBound, Integer maxBound, Integer 1, Null, Text "text"]])
            query_ connection "SELECT NULL, 5" >>= (@?= [(Nothing :: Maybe Text, 5 :: Int)])
            query_ connection "SELECT 0, 1" >>= (@?= [(False, True)])
            query_ connection "SELECT 'a', x'00'" >>= (@?= [("a" :: Text, Just "\0" :: Maybe ByteString)])
        , testCase "nothing converts one type into another" . withMemory $ \connection -> do
            unconverted (query_ connection "SELECT '1'" :: IO [Only Int64])
            unconverted (query_ connection "SELECT 1.0" :: IO [Only Int64])
            unconverted (query_ connection "SELECT 1" :: IO [Only Text])
            unconverted (query_ connection "SELECT x'61'" :: IO [Only Text])
            unconverted (query_ connection "SELECT 'a'" :: IO [Only ByteString])
            unconverted (query_ connection "SELECT NULL" :: IO [Only Text])
            unconverted (query_ connection "SELECT 1" :: IO [Only (Maybe Text)])
            unconverted (query_ connection "SELECT 2" :: IO [Only Bool])
        , testCase "a text has to be UTF-8" . withMemory $ \connection -> do
            unconverted (query_ connection "SELECT CAST(x'ff' AS TEXT)" :: IO [[Value]])
            unconverted (query_ connection "SELECT CAST(x'61eda080' AS TEXT)" :: IO [[Value]])
        , testCase "a row needs as many columns as requested" . withMemory $ \connection -> do
            unconverted (query_ connection "SELECT 1, 2" :: IO [Only Int])
            unconverted (query_ connection "SELECT 1" :: IO [(Int, Int)])
        ]
  where
    values =
        [ (Null, "null")
        , (Integer minBound, "integer")
        , (Integer maxBound, "integer")
        , (Integer (-1), "integer")
        , (Real 1.5, "real")
        , (Real (-(1 / 0)), "real")
        , (Text "", "text")
        , (Text "Ä\0🙂", "text")
        , (Text (Text.replicate 100000 "ü"), "text")
        , (Blob "", "blob")
        , (Blob "\0", "blob")
        , (Blob (ByteString.pack [0 .. 255]), "blob")
        ]
    size = \case
        Text text -> Just (ByteString.length (encodeUtf8 text))
        Blob bytes -> Just (ByteString.length bytes)
        _ -> Nothing

unconverted :: IO [a] -> Assertion
unconverted action = try action >>= either (@?= ConversionError) (const (assertFailure "unexpected success"))

------------------------------------------------------------------------
-- Statements
------------------------------------------------------------------------

statementTests :: TestTree
statementTests =
    testGroup
        "Statements"
        [ testCase "a statement runs once for each row of parameters" . withMemory $ \connection -> do
            execute_ connection "CREATE TABLE number (value)"
            executeMany connection "INSERT INTO number VALUES (?) RETURNING value" [Only (Just n) | n <- [1 .. 3 :: Int]]
            changes connection >>= (@?= 1)
            execute connection "UPDATE number SET value = value + ? WHERE value > ?" (10 :: Int, 1 :: Int)
            changes connection >>= (@?= 2)
            executeMany connection "INSERT INTO number VALUES (?)" ([] :: [Only Int])
            query_ connection "SELECT value FROM number ORDER BY value" >>= (@?= map Only [1, 12, 13 :: Int])
        , testCase "a statement without a query for its rows runs to its end" . withMemory $ \connection -> do
            execute_ connection "CREATE TABLE number (value)"
            execute_ connection "INSERT INTO number VALUES (1), (2), (3) RETURNING value"
            query_ connection "SELECT count(*) FROM number" >>= (@?= [Only (3 :: Int)])
            fails Rejected (execute_ connection secondFails)
        , testCase "the name of a parameter finds its value" . withMemory $ \connection -> do
            queryNamed connection "SELECT :b, :a, :b" [":a" := (1 :: Int), ":b" := ("b" :: Text)] >>= (@?= [[Text "b", Integer 1, Text "b"]])
            queryNamed connection "SELECT 1" [] >>= (@?= [Only (1 :: Int)])
        , testCase "parameters without a value and values without a parameter are refused" . withMemory $ \connection -> do
            misused (query connection "SELECT ?, ?" (Only (1 :: Int)) :: IO [[Value]])
            misused (query connection "SELECT ?" (1 :: Int, 2 :: Int) :: IO [[Value]])
            misused (query_ connection "SELECT ?" :: IO [[Value]])
            misused (queryNamed connection "SELECT :a, :b" [":a" := (1 :: Int)] :: IO [[Value]])
            misused (queryNamed connection "SELECT :a" [":b" := (1 :: Int)] :: IO [[Value]])
            misused (queryNamed connection "SELECT :a, :b" [":a" := (1 :: Int), ":a" := (2 :: Int)] :: IO [[Value]])
            misused (query_ connection "" :: IO [[Value]])
        , testCase "an error names its kind" . withMemory $ \connection -> do
            execute_ connection "CREATE TABLE number (value UNIQUE)"
            execute_ connection "INSERT INTO number VALUES (1)"
            fails Rejected (execute_ connection "SELECT * FROM missing")
            fails Rejected (execute_ connection "no statement")
            fails constraintViolated (execute_ connection "INSERT INTO number VALUES (1)")
            -- The error of one statement doesn’t reach the next one.
            query_ connection "SELECT value FROM number" >>= (@?= [Only (1 :: Int)])
        , testCase "an error in a later row discards the earlier ones" . withMemory $ \connection -> do
            fails Rejected (query_ connection secondFails :: IO [[Value]])
            query_ connection (secondFails <> " LIMIT 1") >>= (@?= [Only (1 :: Int)])
            unconverted (query_ connection "SELECT 1 UNION ALL SELECT 'a'" :: IO [Only Int])
        , testCase "no statement reads a virtual table" . withMemory $ \connection -> do
            forM_ ["json_each('[1]')", "pragma_function_list"] $ \table ->
                fails Rejected (query_ connection ("SELECT * FROM " <> table) :: IO [[Value]])
            mapM_
                (execute_ connection)
                [ "CREATE VIRTUAL TABLE document USING fts5(body)"
                , "CREATE TABLE number (value)"
                , "CREATE VIEW indirect AS SELECT * FROM document"
                , "CREATE TRIGGER copy AFTER INSERT ON number BEGIN INSERT INTO document VALUES (new.value); END"
                , "CREATE TRIGGER look AFTER DELETE ON number BEGIN SELECT * FROM document; END"
                ]
            forM_ ["SELECT * FROM document", "SELECT (SELECT count(*) FROM document)", "INSERT INTO document VALUES ('text')", "SELECT * FROM indirect", "INSERT INTO number VALUES (1)", "DELETE FROM number"] $
                fails Rejected . execute_ connection
        ]
  where
    -- The value in the second row has no absolute one with 64 bits.
    secondFails = "WITH RECURSIVE counted(n) AS (SELECT 1 UNION ALL SELECT n + 1 FROM counted WHERE n < 2) SELECT abs(iif(n = 1, 1, -9223372036854775808)) FROM counted"

------------------------------------------------------------------------
-- Connections
------------------------------------------------------------------------

connectionTests :: TestTree
connectionTests =
    testGroup
        "Connections"
        [ testCase "the library is new enough" (isLibrarySupported @?= True)
        , testCase "a closed connection refuses every use" $ do
            connection <- withMemory pure
            misused (query_ connection "SELECT 1" :: IO [[Value]])
            misused (inTransaction connection)
            misused (changes connection)
            close connection
        , testCase "only an existing database without a link can be opened" . withFile $ \path -> do
            fails Unopenable (openFile (Char8.pack (path <> ".missing")))
            createSymbolicLink path (path <> ".link")
            fails Unopenable (openFile (Char8.pack (path <> ".link")))
            ByteString.writeFile path (ByteString.replicate 4096 65)
            withOpen path $ \connection -> fails Damaged (query_ connection "SELECT * FROM sqlite_schema" :: IO [[Value]])
        , testCase "a damaged table is noticed" . withFile $ \path -> do
            withOpen path (`execute_` "CREATE TABLE number (value)")
            stored <- ByteString.readFile path
            ByteString.writeFile path (ByteString.take 4096 stored <> ByteString.replicate (ByteString.length stored - 4096) 65)
            withOpen path $ \connection -> fails Damaged (query_ connection "SELECT * FROM number" :: IO [[Value]])
        , testCase "an exception between two statements ends the connection and rolls back" . withFile $ \path -> do
            result <- try . withOpen path $ \connection -> do
                inTransaction connection >>= (@?= False)
                execute_ connection "CREATE TABLE number (value)"
                execute_ connection "BEGIN"
                execute_ connection "INSERT INTO number VALUES (1)"
                inTransaction connection >>= (@?= True)
                throwIO CallbackFailure :: IO ()
            result @?= Left CallbackFailure
            withOpen path $ \connection -> query_ connection "SELECT count(*) FROM number" >>= (@?= [Only (0 :: Int)])
        , testCase "the lock of another connection is reported at once" . withFile $ \path ->
            withOpen path $ \first -> withOpen path $ \second -> do
                query_ second "PRAGMA busy_timeout" >>= (@?= [Only (0 :: Int)])
                execute_ first "BEGIN EXCLUSIVE"
                fails Blocked (execute_ second "BEGIN IMMEDIATE")
                execute_ first "ROLLBACK"
                execute_ second "BEGIN IMMEDIATE"
                -- SQLite has another code for a lock of the same connection.
                fails Blocked (execute_ second "PRAGMA wal_checkpoint")
        , testCase "a row has the columns that the table has now" . withFile $ \path ->
            withOpen path $ \first -> withOpen path $ \second -> do
                mapM_ (execute_ second) ["CREATE TABLE number (one, two)", "INSERT INTO number VALUES (1, 2)"]
                let columns = query_ first "SELECT * FROM number"
                columns >>= (@?= [[Integer 1, Integer 2]])
                execute_ second "ALTER TABLE number ADD COLUMN three DEFAULT 3"
                columns >>= (@?= [[Integer 1, Integer 2, Integer 3]])
                execute_ second "ALTER TABLE number DROP COLUMN one"
                columns >>= (@?= [[Integer 2, Integer 3]])
        , testCase "an exception ends the statement, so the connection can be closed" . withFile $ \path -> do
            connection <- openFile (Char8.pack path)
            execute_ connection "CREATE TABLE number (value)"
            result <- try (query connection "SELECT ?" [throwing] :: IO [[Value]])
            result @?= Left CallbackFailure
            withOpen path $ \other -> execute_ other "DROP TABLE number"
            close connection
            misused (inTransaction connection)
        , testCase "no exception keeps a connection from being closed" . withMemory $ \connection@(Connection variable) -> do
            closing <- withMVar variable $ \_ -> do
                closing <- forkIO (close connection)
                awaitStatus (== ThreadBlocked BlockedOnMVar) closing
                stopping <- forkIO (killThread closing)
                awaitStatus (/= ThreadRunning) stopping
                pure closing
            awaitStatus (== ThreadFinished) closing
            misused (inTransaction connection)
        , testCase "the end of a connection stops the threads that share it" . withFile $ \path -> do
            connection <- openFile (Char8.pack path)
            ended <- replicateM 4 $ do
                variable <- newEmptyMVar
                _ <- forkIO (try (misused (forever (rows connection))) >>= putMVar variable)
                pure variable
            replicateM_ 100 (rows connection)
            close connection
            forM_ ended (takeMVar >=> either (throwIO @SomeException) pure)
        ]
  where
    throwing = throw CallbackFailure :: Value
    rows connection = query connection "SELECT ?, value FROM (SELECT 1 AS value UNION ALL SELECT 2)" (Only ("text" :: Text)) >>= (@?= [[Text "text", Integer 1], [Text "text", Integer 2]])

awaitStatus :: (ThreadStatus -> Bool) -> ThreadId -> IO ()
awaitStatus expected thread = threadStatus thread >>= \status -> unless (expected status) (yield >> awaitStatus expected thread)

withFile :: (FilePath -> IO a) -> IO a
withFile use = withSystemTempDirectory "eselsohr-binding" $ \directory -> do
    let path = directory </> "database"
    ByteString.writeFile path ""
    use path

withOpen :: FilePath -> (Connection -> IO a) -> IO a
withOpen path = bracket (openFile (Char8.pack path)) close

fails :: ErrorKind -> IO a -> Assertion
fails kind action = try action >>= assertLeft kind . either (Left . errorKind) Right

misused :: IO a -> Assertion
misused action = try action >>= either (\(MisuseError _) -> pure ()) (const (assertFailure "unexpected success"))
