{- |
Module      : CleanupTests
Description : Tests of removing the files of deleted collections

What the command prints, and that a running server prevents it, is tested in @ExecutableTests@ of the web suite.
-}
module CleanupTests (cleanupTests) where

import BackupDirectoryTests (withCollections)
import BackupTests (contents, rows)
import Control.Monad (forM_, replicateM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder (byteString, toLazyByteString, word32BE)
import Data.ByteString.Lazy qualified as Lazy
import Data.Time (UTCTime (..), fromGregorian)
import Data.Word (Word32)
import Database.SQLite.Simple (SQLData)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Store.SQLite.BackupDirectory (BackupFile (..), Completeness (..), backupFileName)
import Eselsohr.Store.SQLite.Check (CopyError (..))
import Eselsohr.Store.SQLite.Cleanup
import Eselsohr.Store.SQLite.Delete (deleteCollection)
import Eselsohr.Store.SQLite.Lock (ExclusiveLock, holdExclusiveLock)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, OpenError (..), withExistingCollection)
import LinkTree (bearerOf, instant)
import SqliteFixtures
import System.Directory (createDirectory, listDirectory, removeFile, renameFile)
import System.FilePath (takeFileName, (</>))
import System.IO (hClose)
import System.Posix.Files (createSymbolicLink)
import System.Posix.Temp (mkstemps)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))

cleanupTests :: TestTree
cleanupTests = testGroup "Cleanup" [removalTests, refusalTests]

------------------------------------------------------------------------
-- Removed files
------------------------------------------------------------------------

removalTests :: TestTree
removalTests =
    testGroup
        "Removed files"
        [ testCase "the file of a deleted collection and its journal go, and its neighbor stays as it was" . withDeleted $ \root _ -> do
            lock <- alone root
            neighbor <- ByteString.readFile (pathOf root otherCollection)
            -- SQLite ignores a journal that starts with zeros.
            ByteString.writeFile (pathIn root <> "-journal") (ByteString.replicate 600 0)
            cleanUp lock Nothing >>= (@?= Right [(collection, Right Removed)])
            contents (directoryOf root) >>= assertSame [(pathOf root otherCollection, neighbor)]
            cleanUp lock Nothing >>= (@?= Right [])
        , testCase "a file stays as long as the directory has a backup of its collection" . withDeleted $ \root target -> do
            lock <- alone root
            before <- contents (directoryOf root)
            let place owner kind = target </> filePath (backupFileName (BackupFile owner (UTCTime (fromGregorian 2026 12 25) 0) kind))
            forM_ [Complete, Incomplete] $ \kind -> do
                ByteString.writeFile (place collection kind) ""
                cleanUp lock (Just (osPath target)) >>= (@?= Right [(collection, Right Kept)])
                contents (directoryOf root) >>= assertSame before
                removeFile (place collection kind)

            forM_ [place otherCollection Complete, target </> "copy of " <> filePath (backupFileName (BackupFile collection (UTCTime (fromGregorian 2026 12 25) 0) Complete))] (`ByteString.writeFile` "")
            cleanUp lock (Just (osPath target)) >>= (@?= Right [(collection, Right Removed)])
        , testCase "a collection whose deletion was interrupted at its end has its contents again" . withCollections $ \root _ -> do
            lock <- alone root
            let path = pathIn root
            before <- ByteString.readFile path
            expected <- withExistingCollection root collection rows >>= requireRight
            deleteStored root
            ByteString.writeFile (path <> "-journal") (journalOf before)

            cleanUp lock Nothing >>= (@?= Right [])
            withExistingCollection root collection rows >>= requireRight >>= assertSame expected
        , testCase "what interrupted backups and restores left goes, and no other file" . withCollections $ \root _ -> do
            lock <- alone root
            let directory = directoryOf root
                others = ["backup.tmp", "backup-older.tmp", "backupAbc12.tmp", "backupAbc1234.tmp", "backupAbc-12.tmp", "backupAbc12é.tmp", "old-backupAbc123.tmp", "backupAbc123.tmp.old", "backupAbc123", "restore.tmp.old", "restore.tmp-old", "copy.tmp"]
            forM_ others $ \name -> ByteString.writeFile (directory </> name) ""
            ByteString.writeFile (directory </> "backupAbc124.tmp") "kept"
            before <- contents directory

            forM_ ["restore.tmp", "restore.tmp-journal", "restore.tmp-wal", "restore.tmp-shm"] $ \name -> ByteString.writeFile (directory </> name) "left"
            -- Several files, so that their random names contain letters of both cases and digits.
            replicateM_ 20 (mkstemps (directory </> "backup") ".tmp" >>= hClose . snd)
            cleanUp lock Nothing >>= (@?= Right [])
            contents directory >>= assertSame before
        ]

-- | The journal of an interrupted write that changed every page, in the format of <https://www.sqlite.org/fileformat2.html#the_rollback_journal>.
journalOf :: ByteString -> ByteString
journalOf database = Lazy.toStrict . toLazyByteString $ header <> byteString (ByteString.replicate (512 - 28) 0) <> foldMap record [1 .. pages]
  where
    -- No nonce, and the lengths of a sector and a page.
    header = byteString (ByteString.pack [0xd9, 0xd5, 0x05, 0xf9, 0x20, 0xa1, 0x63, 0xd7]) <> foldMap word32BE [pages, 0, pages, 512, pageSize]
    pageSize = 4096 :: Word32
    pages = fromIntegral (ByteString.length database) `div` pageSize

    record number = word32BE number <> byteString page <> word32BE checksum
      where
        page = ByteString.take 4096 (ByteString.drop (4096 * (fromIntegral number - 1)) database)
        checksum = sum [fromIntegral (ByteString.index page offset) | offset <- [3896, 3696 .. 1]]

------------------------------------------------------------------------
-- Files that stay
------------------------------------------------------------------------

refusalTests :: TestTree
refusalTests =
    testGroup
        "Files that stay"
        [ refused "an empty file" (Refused NotDatabase) $ \path -> ByteString.writeFile path ""
        , refused "a text" (NotOpened InvalidMetadata) $ \path -> ByteString.writeFile path (ByteString.replicate 5000 65)
        , refused "a file without its last byte" (Refused WrongLength) $ \path -> ByteString.readFile path >>= ByteString.writeFile path . ByteString.dropEnd 1
        , refused "a newer schema version" (Refused UnsupportedVersion) (changing ["PRAGMA user_version = 2"])
        , refused "another definition" (Refused ForeignSchema) (changing ["CREATE TABLE note (text TEXT)"])
        , refused "a write-ahead log" (Refused UnsupportedJournal) (changing ["PRAGMA journal_mode = WAL"])
        , refused "the identity of another collection" (Refused InvalidIdentity) (changing ["UPDATE collection_meta SET collection_id = x'123e4567e89b42d3a456426614174009'"])
        , refused "an article without any grant" (Refused NoOwner) (changing ["INSERT INTO article (id, title, title_folded, url, state, created_at) VALUES (zeroblob(16), 'title', 'title', 'https://example.com/', 'unread', 0)"])
        , refused "a tag without its article" (Refused Damaged) (changing ["INSERT INTO article_tag VALUES (zeroblob(16), 'haskell')"])
        , refused "a permission without its grant" (Refused Damaged) (changing ["INSERT INTO capability_permission VALUES (zeroblob(16), 'read')"])
        , refused "a link" (NotOpened Unavailable) $ \path -> renameFile path (path <> "-target") >> createSymbolicLink (path <> "-target") path
        , refused "a directory" (NotOpened Unavailable) $ \path -> removeFile path >> createDirectory path
        , refused "a deleted collection with a file that can’t be removed" NotRemoved $ \path -> createDirectory (path <> "-shm")
        , testCase "a deleted collection that another connection reads" . withDeleted $ \root _ ->
            SQL.withConnection (pathIn root) $ \connection -> do
                forM_ ["BEGIN", "SELECT count(*) FROM article"] $ \statement -> SQL.query_ connection statement :: IO [[SQLData]]
                staysWith (NotOpened Busy) root
        , testCase "everything if a directory can’t be read or a leftover can’t be removed" . withDeleted $ \root target -> do
            lock <- alone root
            ByteString.writeFile (directoryOf root </> "restore.tmp") "left"
            before <- contents (directoryOf root)
            cleanUp lock (Just (osPath (target </> "missing"))) >>= (@?= Left NoBackups)
            contents (directoryOf root) >>= assertSame before

            removeFile (directoryOf root </> "restore.tmp")
            createDirectory (directoryOf root </> "restore.tmp")
            cleanUp lock Nothing >>= (@?= Left NoCollections)
            contents (directoryOf root) >>= assertSame (filter ((/= "restore.tmp") . takeFileName . fst) before)
        ]
  where
    changing :: [SQL.Query] -> FilePath -> IO ()
    changing statements path = SQL.withConnection path $ \connection -> forM_ statements $ \statement -> SQL.query_ connection statement :: IO [[SQLData]]

refused :: String -> CleanupProblem -> (FilePath -> IO ()) -> TestTree
refused name problem change = testCase name . withDeleted $ \root _ -> change (pathIn root) >> staysWith problem root

staysWith :: CleanupProblem -> CollectionDirectory -> Assertion
staysWith problem root = do
    names <- listDirectory (directoryOf root)
    before <- contents (directoryOf root)

    lock <- alone root
    cleanUp lock Nothing >>= (@?= Right [(collection, Left problem)])
    listDirectory (directoryOf root) >>= (@?= names) . filter (/= "lock")
    contents (directoryOf root) >>= assertSame before

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

withDeleted :: (CollectionDirectory -> FilePath -> IO a) -> IO a
withDeleted use = withCollections $ \root target -> deleteStored root >> use root target

deleteStored :: CollectionDirectory -> IO ()
deleteStored root = withFileAt (pathIn root) (\connection -> deleteCollection connection (bearerOf 1) (pure instant)) >>= (@?= Right (Right ()))

alone :: CollectionDirectory -> IO ExclusiveLock
alone root = holdExclusiveLock root >>= requireRight

pathIn :: CollectionDirectory -> FilePath
pathIn root = pathOf root collection
