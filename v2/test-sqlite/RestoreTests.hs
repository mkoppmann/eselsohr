{- |
Module      : RestoreTests
Description : Tests of replacing a collection by a backup

The tests restore a backup over collections that have changed since then, were interrupted during a write, or are damaged, and compare the rows and files afterward.
'interruptionTests' stop after each of the 'replacementSteps' and look at what the end of the process would leave behind.
How the command reads a backup, and that a running server prevents it, is tested with the executable, in @ExecutableTests@ of the web suite.
-}
module RestoreTests (restoreTests) where

import BackupTests (contents, fill, rows, withStored)
import CheckTests (filledCollection)
import Control.Monad (forM, forM_)
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Database.SQLite.Simple (Connection, SQLData)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.SQLite.Articles (StoreError (..))
import Eselsohr.Store.SQLite.Backup (withBackup)
import Eselsohr.Store.SQLite.Check (CopyError (..), inOrder)
import Eselsohr.Store.SQLite.Descendants (revokeLink)
import Eselsohr.Store.SQLite.Lock (ExclusiveLock, holdExclusiveLock)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, OpenError (..), collectionPath, directoryPath, withExistingCollection)
import Eselsohr.Store.SQLite.Restore
import LinkTree (bearerOf, grantTree, identifierOf, instant, storedGrants, writesOf)
import SqliteFixtures
import System.Directory (copyFile, createDirectory, listDirectory)
import System.FilePath ((</>))
import System.IO (IOMode (..), withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink, fileMode, getSymbolicLinkStatus, ownerReadMode, setFileMode)
import System.Posix.User (getEffectiveUserID)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))

restoreTests :: TestTree
restoreTests = testGroup "Restore" [resultTests, interruptionTests, refusalTests]

------------------------------------------------------------------------
-- The restored collection
------------------------------------------------------------------------

resultTests :: TestTree
resultTests =
    testGroup
        "The restored collection"
        [ testCase "it has every row of the backup, and its neighbor stays as it was" . withStored $ \directory root stored -> do
            fill stored
            expected <- rows stored
            backup <- withBackup 0 root collection ByteString.hGetContents >>= requireRight
            SQL.execute_ stored "DELETE FROM article WHERE rowid % 2 = 0"
            copyFile (pathIn root) (collectionPath root otherCollection)
            setFileMode (pathIn root) 0o644
            neighbor <- ByteString.readFile (collectionPath root otherCollection)

            lock <- alone root
            restore lock (Just collection) backup >>= (@?= Right collection)
            contents directory >>= assertSame [(pathIn root, backup), (collectionPath root otherCollection, neighbor)]
            assertPrivate (pathIn root)
            withExistingCollection root collection rows >>= requireRight >>= assertSame expected
        , testCase "it replaces a file of a newer version" . withStored $ \directory root stored -> do
            backup <- filledCollection
            SQL.execute_ stored "PRAGMA user_version = 2"
            withExistingCollection root collection (const (pure ())) >>= (@?= Left UnsupportedSchema)
            lock <- alone root
            restore lock (Just collection) backup >>= (@?= Right collection)
            contents directory >>= assertSame [(pathIn root, backup)]
        , testCase "it leaves the target of a link in the place of the copy alone" . withDirectory $ \directory root -> do
            backup <- filledCollection
            ByteString.writeFile (directory </> "target") "kept"
            createSymbolicLink (directory </> "target") (pathOfCopy root)
            lock <- alone root
            restore lock Nothing backup >>= (@?= Right collection)
            contents directory >>= assertSame [(pathIn root, backup), (directory </> "target", "kept")]
        , testCase "it needs no previous file, whether a replacement is permitted or not" $ do
            backup <- filledCollection
            forM_ [Nothing, Just collection] $ \replaced -> withDirectory $ \directory root -> do
                lock <- alone root
                restore lock replaced backup >>= (@?= Right collection)
                contents directory >>= assertSame [(pathIn root, backup)]
                assertPrivate (pathIn root)
        , testCase "a link that was revoked after the backup works again" . withStored $ \_ root stored -> do
            backup <- withBackup 0 root collection ByteString.hGetContents >>= requireRight
            let edit connection = sequence [write connection (pure instant) | ("edit", write) <- writesOf 2]
            revokeLink stored (bearerOf 1) (pure instant) (identifierOf 2) >>= (@?= Right ())
            edit stored >>= (@?= [Left StoreDenied])

            lock <- alone root
            restore lock (Just collection) backup >>= (@?= Right collection)
            withExistingCollection root collection storedGrants >>= requireRight >>= assertSame (toList grantTree)
            withExistingCollection root collection edit >>= (@?= Right [Right ()])
        ]
  where
    assertPrivate path = do
        status <- getSymbolicLinkStatus path
        fileMode status .&. 0o777 @?= 0o600

------------------------------------------------------------------------
-- Interruptions
------------------------------------------------------------------------

{- | For each state in which a collection can be, stop after each step.
A copy of the directory then has to open with the previous rows, or from the fourth step on with those of the backup.
In the directory itself, the next restore has to succeed.
-}
interruptionTests :: TestTree
interruptionTests =
    testGroup
        "Interruptions"
        [ testCase name $ do
            (previous, files) <- state
            (_, leftovers) <- needed
            backup <- filledCollection
            forM_ [0 .. 5] $ \count -> withDirectory $ \directory root -> do
                forM_ files $ \(suffix, bytes) -> ByteString.writeFile (pathIn root <> suffix) bytes
                ByteString.writeFile (directory </> "restore.tmp") backup
                lock <- alone root
                let steps = replacementSteps lock collection
                length steps @?= 5
                inOrder (take count steps) >>= (@?= Right ())

                left <- openedElsewhere directory
                restored <- openedAs collection backup
                let expected = if count < 4 then previous else Contains restored
                assertBool ("after step " <> show count) (expected == Anything || left == expected)

                -- SQLite would apply this journal to the next copy.
                forM_ leftovers $ \(suffix, bytes) -> ByteString.writeFile (directory </> "restore.tmp" <> suffix) bytes
                restore lock (Just collection) backup >>= (@?= Right collection)
                contents directory >>= assertSame [(pathIn root, backup)]
        | (name, state) <- states
        ]

-- | What can be expected of a file before it is replaced.
data Expected = Contains [[[SQLData]]] | NoFile | Anything
    deriving stock (Eq)

-- | The files of a collection, named by what follows its path, and what they contain.
states :: [(String, IO (Expected, [(String, ByteString)]))]
states =
    [ ("an empty directory", pure (NoFile, []))
    , ("an intact collection", interrupted [""] "PRAGMA user_version")
    , ("a journal that SQLite needs", needed)
    , ("a journal that SQLite ignores", ignored)
    , ("a damaged file", damaged ignored [""])
    , ("a damaged file with a journal that SQLite needs", damaged needed ["", "-journal"])
    , ("a damaged file with a journal that SQLite ignores", damaged ignored ["", "-journal"])
    , ("a journal without its file", (NoFile,) . drop 1 . snd <$> needed)
    , ("a write-ahead log", logged)
    , ("a damaged file with a write-ahead log", damaged logged ["", "-wal", "-shm"])
    , ("a write-ahead log without its file", (NoFile,) . drop 1 . snd <$> logged)
    ]
  where
    logged = withPresent $ \path stored -> do
        _ <- SQL.query_ stored "PRAGMA journal_mode = WAL" :: IO [[SQLData]]
        SQL.execute_ stored "UPDATE article SET state = 'read'"
        (,) . Contains <$> rows stored <*> readFiles path ["", "-wal", "-shm"]

    damaged state suffixes = do
        (_, files) <- state
        pure (Anything, [(suffix, if null suffix then ByteString.replicate 5000 65 <> ByteString.drop 5000 bytes else bytes) | (suffix, bytes) <- files, suffix `elem` suffixes])

-- | A file that already contains a part of an interrupted write, and the journal that undoes it.
needed :: IO (Expected, [(String, ByteString)])
needed = do
    result@(_, files) <- interrupted ["", "-journal"] "UPDATE article SET title = 'Changed ' || title"
    (_, intact) <- interrupted [""] "PRAGMA user_version"
    assertBool "the write changed nothing yet" (take 1 files /= intact)
    pure result

-- | A journal of a write that was interrupted before it changed the file. It starts with zeros.
ignored :: IO (Expected, [(String, ByteString)])
ignored = do
    result@(_, files) <- interrupted ["", "-journal"] "UPDATE article SET state = 'read' WHERE rowid = 1"
    fmap (ByteString.take 8) (lookup "-journal" files) @?= Just (ByteString.replicate 8 0)
    pure result

-- | The files during a transaction, before which the collection had these rows.
interrupted :: [String] -> SQL.Query -> IO (Expected, [(String, ByteString)])
interrupted suffixes statement = withPresent $ \path stored -> do
    before <- rows stored
    -- With so little memory, SQLite writes changed pages to the file before the commit.
    SQL.execute_ stored "PRAGMA cache_size = 1"
    SQL.execute_ stored "BEGIN IMMEDIATE"
    _ <- SQL.query_ stored statement :: IO [[SQLData]]
    files <- readFiles path suffixes
    SQL.execute_ stored "ROLLBACK"
    pure (Contains before, files)

-- | A collection with other rows than the backup.
withPresent :: (FilePath -> Connection -> IO a) -> IO a
withPresent use = withStored $ \_ root stored -> fill stored >> use (pathIn root) stored

readFiles :: FilePath -> [String] -> IO [(String, ByteString)]
readFiles path suffixes = forM suffixes $ \suffix -> (suffix,) <$> ByteString.readFile (path <> suffix)

-- | Open the collection in a copy of the directory, because opening it can already change its files.
openedElsewhere :: FilePath -> IO Expected
openedElsewhere directory = withDirectory $ \copy root -> do
    files <- contents directory
    forM_ files $ \(path, bytes) -> ByteString.writeFile (copy </> drop (length directory + 1) path) bytes
    opened <- withExistingCollection root collection rows
    pure $ case opened of
        Right stored -> Contains stored
        Left Missing -> NoFile
        Left _ -> Anything

-- | The rows in the bytes of a collection.
openedAs :: CollectionId -> ByteString -> IO [[[SQLData]]]
openedAs identity bytes = withDirectory $ \_ root -> do
    ByteString.writeFile (collectionPath root identity) bytes
    withExistingCollection root identity rows >>= requireRight

------------------------------------------------------------------------
-- Refusals
------------------------------------------------------------------------

refusalTests :: TestTree
refusalTests =
    testGroup
        "Refusals"
        [ testCase "a stored collection that nobody asked to replace" $ do
            backup <- filledCollection
            forM_
                [ (`ByteString.writeFile` backup)
                , (`ByteString.writeFile` "")
                , createSymbolicLink "missing"
                ]
                $ \make -> refuses (AlreadyStored collection) Nothing backup (make . pathIn)
        , testCase "a backup of another collection than the one to replace" $ do
            backup <- filledCollection
            refuses (OtherCollection collection) (Just otherCollection) backup $ \root ->
                forM_ [collection, otherCollection] $ \identity -> ByteString.writeFile (collectionPath root identity) backup
        , testCase "a stored file that contains another collection" $ do
            backup <- filledCollection
            other <- changed backup ["UPDATE collection_meta SET collection_id = x'123e4567e89b42d3a456426614174001'"]
            refuses (OtherStored otherCollection) (Just collection) backup $ \root -> ByteString.writeFile (pathIn root) other
        , testCase "every input that is no complete collection" $ do
            backup <- filledCollection
            foreign' <- changed backup ["CREATE VIEW additional AS SELECT * FROM article"]
            newer <- changed backup ["PRAGMA user_version = 2"]
            withLog <- changed backup ["PRAGMA journal_mode = WAL"]
            deleted <- changed backup ["DELETE FROM capability_permission", "DELETE FROM capability"]
            damaged <- changed backup ["PRAGMA foreign_keys = OFF", "INSERT INTO article_tag VALUES (zeroblob(16), 'haskell')"]
            forM_
                [ ("", NotDatabase)
                , ("a text", NotDatabase)
                , (ByteString.dropEnd 1 backup, WrongLength)
                , (ByteString.take 70000 backup, WrongLength)
                , (backup <> "\n", WrongLength)
                , (withLog, UnsupportedJournal)
                , (newer, UnsupportedVersion)
                , (foreign', ForeignSchema)
                , (damaged, Damaged)
                , (deleted, NoOwner)
                ]
                $ \(input, reason) -> do
                    refuses (InvalidBackup reason) (Just collection) input $ \root -> ByteString.writeFile (pathIn root) backup
                    refuses (InvalidBackup reason) Nothing input (const (pure ()))
        , testCase "an input that can’t be read" . withDirectory $ \directory root -> do
            ByteString.writeFile (pathIn root) "kept"
            lock <- alone root
            withSystemTempDirectory "eselsohr-restore" $ \other ->
                withBinaryFile (other </> "backup") WriteMode (restoreCollection lock (Just collection)) >>= (@?= Left NotRead)
            contents directory >>= assertSame [(pathIn root, "kept")]
        , testCase "a stored collection that another connection uses" $ do
            backup <- filledCollection
            forM_
                [ ["BEGIN", "SELECT count(*) FROM article"]
                , ["BEGIN IMMEDIATE", "UPDATE article SET state = 'read'"]
                , ["PRAGMA journal_mode = WAL", "SELECT count(*) FROM article"]
                , ["PRAGMA journal_mode = WAL", "BEGIN", "SELECT count(*) FROM article"]
                ]
                $ \statements -> withStored $ \directory root stored -> do
                    forM_ statements $ \statement -> SQL.query_ stored statement :: IO [[SQLData]]
                    before <- contents directory
                    lock <- alone root
                    restore lock (Just collection) backup >>= (@?= Left (NotRecovered Busy))
                    -- The index of a write-ahead log changes with every connection.
                    let withoutIndex = filter ((/= pathIn root <> "-shm") . fst)
                    contents directory >>= assertSame (withoutIndex before) . withoutIndex
        , testCase "a stored collection that can’t be written, because SQLite would not lock it" . withStored $ \directory root stored -> do
            backup <- filledCollection
            forM_ ["BEGIN", "SELECT count(*) FROM article"] $ \statement -> SQL.query_ stored statement :: IO [[SQLData]]
            setFileMode (pathIn root) ownerReadMode
            before <- contents directory
            lock <- alone root
            -- Root can write it anyway.
            user <- getEffectiveUserID
            restore lock (Just collection) backup >>= (@?= Left (NotRecovered (if user == 0 then Busy else Unavailable)))
            contents directory >>= assertSame before
        , testCase "something else in the place of the collection or its journal" $ do
            backup <- filledCollection
            refuses (NotRecovered Unavailable) (Just collection) backup (createDirectory . pathIn)
            refuses (NotRecovered Unavailable) (Just collection) backup $ \root -> ByteString.writeFile (pathIn root <> "-target") backup >> createSymbolicLink (pathIn root <> "-target") (pathIn root)
            refuses (NotRecovered DatabaseFault) (Just collection) backup $ \root -> ByteString.writeFile (pathIn root) backup >> createDirectory (pathIn root <> "-journal")
            -- The journal of a missing file is no concern of SQLite.
            refuses NotReplaced Nothing backup $ \root -> createDirectory (pathIn root <> "-journal")
        , testCase "a directory that can’t hold the copy" $ do
            backup <- filledCollection
            refuses NotWritten Nothing backup (\root -> createDirectory (pathIn root) >> createDirectory (pathOfCopy root))
        ]
  where
    changed bytes statements = withDirectory $ \_ root -> do
        ByteString.writeFile (pathIn root) bytes
        SQL.withConnection (pathIn root) $ \connection -> forM_ statements $ \statement -> SQL.query_ connection statement :: IO [[SQLData]]
        ByteString.readFile (pathIn root)

-- | Restore the backup in a directory prepared by the action, and expect this error and unchanged files.
refuses :: RestoreError -> Maybe CollectionId -> ByteString -> (CollectionDirectory -> IO ()) -> Assertion
refuses expected replaced backup prepare = withDirectory $ \directory root -> do
    prepare root
    names <- listDirectory directory
    before <- contents directory

    lock <- alone root
    restore lock replaced backup >>= (@?= Left expected)
    listDirectory directory >>= (@?= names) . filter (/= "lock")
    contents directory >>= assertSame before

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

restore :: ExclusiveLock -> Maybe CollectionId -> ByteString -> IO (Either RestoreError CollectionId)
restore lock replaced backup = withSystemTempDirectory "eselsohr-restore" $ \directory -> do
    ByteString.writeFile (directory </> "backup") backup
    withBinaryFile (directory </> "backup") ReadMode (restoreCollection lock replaced)

alone :: CollectionDirectory -> IO ExclusiveLock
alone root = holdExclusiveLock root >>= requireRight

pathIn :: CollectionDirectory -> FilePath
pathIn root = collectionPath root collection

pathOfCopy :: CollectionDirectory -> FilePath
pathOfCopy root = directoryPath root </> "restore.tmp"
