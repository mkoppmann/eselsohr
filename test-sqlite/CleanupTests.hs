{- |
Module      : CleanupTests
Description : Tests of removing the files of deleted collections

What the command prints, and that a running server prevents it, is tested in @test-app@.
-}
module CleanupTests (cleanupTests) where

import CollectionFiles
import Control.Monad (forM_, replicateM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder (byteString, toLazyByteString, word32BE)
import Data.ByteString.Lazy qualified as Lazy
import Data.Time (UTCTime (..), fromGregorian)
import Database (withConnection)
import Eselsohr.SQLite (Value)
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store.SQLite.BackupDirectory (BackupFile (..), Completeness (..), backupFileName)
import Eselsohr.Store.SQLite.Check (CopyError (..))
import Eselsohr.Store.SQLite.Cleanup
import Eselsohr.Store.SQLite.Open (CollectionDirectory, OpenError (..), withExistingCollection)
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
            contents root >>= assertSame [(pathOf root otherCollection, neighbor)]
            cleanUp lock Nothing >>= (@?= Right [])
        , testCase "a file stays as long as the directory has a backup of its collection" . withDeleted $ \root target -> do
            lock <- alone root
            before <- contents root
            let place owner kind = target </> filePath (backupFileName (BackupFile owner (UTCTime (fromGregorian 2026 12 25) 0) kind))
            forM_ [Complete, Incomplete] $ \kind -> do
                ByteString.writeFile (place collection kind) ""
                cleanUp lock (Just (osPath target)) >>= (@?= Right [(collection, Right Kept)])
                contents root >>= assertSame before
                removeFile (place collection kind)

            forM_ [place otherCollection Complete, target </> "copy of " <> filePath (backupFileName (BackupFile collection (UTCTime (fromGregorian 2026 12 25) 0) Complete))] (`ByteString.writeFile` "")
            cleanUp lock (Just (osPath target)) >>= (@?= Right [(collection, Right Removed)])
        , testCase "a collection whose deletion was interrupted at its end has its contents again" . withCollections $ \root _ -> do
            lock <- alone root
            let path = pathIn root
            before <- ByteString.readFile path
            expected <- withExistingCollection root collection rows >>= requireRight
            deleteStored path
            ByteString.writeFile (path <> "-journal") (journalOf before)

            cleanUp lock Nothing >>= (@?= Right [])
            withExistingCollection root collection rows >>= requireRight >>= assertSame expected
        , testCase "what interrupted backups and restores left goes, and no other file" . withCollections $ \root _ -> do
            lock <- alone root
            let directory = directoryOf root
                others = ["backup.tmp", "backup-older.tmp", "backupAbc12.tmp", "backupAbc1234.tmp", "backupAbc-12.tmp", "backupAbc12é.tmp", "old-backupAbc123.tmp", "backupAbc123.tmp.old", "backupAbc123", "restore.tmp.old", "restore.tmp-old", "copy.tmp"]
            forM_ others $ \name -> ByteString.writeFile (directory </> name) ""
            ByteString.writeFile (directory </> "backupAbc124.tmp") "kept"
            before <- contents root

            forM_ ["restore.tmp", "restore.tmp-journal", "restore.tmp-wal", "restore.tmp-shm"] $ \name -> ByteString.writeFile (directory </> name) "left"
            -- Several files, so that their random names contain letters of both cases and digits.
            replicateM_ 20 (mkstemps (directory </> "backup") ".tmp" >>= hClose . snd)
            cleanUp lock Nothing >>= (@?= Right [])
            contents root >>= assertSame before
        ]

-- | The journal of an interrupted write that changed every page.
journalOf :: ByteString -> ByteString
journalOf database = Lazy.toStrict . toLazyByteString $ journalStart pages database <> foldMap record [1 .. pages]
  where
    pages = fromIntegral (ByteString.length database `div` 4096)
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
        , refused "a newer schema version" (Refused UnsupportedVersion) (change ["PRAGMA user_version = 2"])
        , refused "another definition" (Refused ForeignSchema) (change ["CREATE TABLE note (text TEXT)"])
        , refused "a write-ahead log" (Refused UnsupportedJournal) (change ["PRAGMA journal_mode = WAL"])
        , refused "the identity of another collection" (Refused InvalidIdentity) (setIdentity otherCollection)
        , refused "an article without any grant" (Refused NoOwner) (change ["INSERT INTO article (id, title, title_folded, url, state, created_at) VALUES (zeroblob(16), 'title', 'title', 'https://example.com/', 'unread', 0)"])
        , refused "a tag without its article" (Refused Damaged) (change ["INSERT INTO article_tag VALUES (zeroblob(16), 'haskell')"])
        , refused "a permission without its grant" (Refused Damaged) (change ["INSERT INTO capability_permission VALUES (zeroblob(16), 'read')"])
        , refused "a link" (NotOpened Unavailable) $ \path -> renameFile path (path <> "-target") >> createSymbolicLink (path <> "-target") path
        , refused "a directory" (NotOpened Unavailable) $ \path -> removeFile path >> createDirectory path
        , refused "a deleted collection with a file that can’t be removed" NotRemoved $ \path -> createDirectory (path <> "-shm")
        , testCase "a deleted collection that another connection reads" . withDeleted $ \root _ ->
            withConnection (pathIn root) $ \connection -> do
                forM_ ["BEGIN", "SELECT count(*) FROM article"] $ \statement -> SQL.query_ connection statement :: IO [[Value]]
                staysWith (NotOpened Busy) root
        , testCase "everything if a directory can’t be read or a leftover can’t be removed" . withDeleted $ \root target -> do
            lock <- alone root
            ByteString.writeFile (directoryOf root </> "restore.tmp") "left"
            before <- contents root
            keepingFiles root (cleanUp lock (Just (osPath (target </> "missing")))) >>= (@?= Left NoBackups)

            removeFile (directoryOf root </> "restore.tmp")
            createDirectory (directoryOf root </> "restore.tmp")
            cleanUp lock Nothing >>= (@?= Left NoCollections)
            contents root >>= assertSame (filter ((/= "restore.tmp") . takeFileName . fst) before)
        ]

refused :: String -> CleanupProblem -> (FilePath -> IO ()) -> TestTree
refused name problem prepare = testCase name . withDeleted $ \root _ -> prepare (pathIn root) >> staysWith problem root

staysWith :: CleanupProblem -> CollectionDirectory -> Assertion
staysWith problem root = do
    names <- listDirectory (directoryOf root)
    lock <- alone root
    keepingFiles root (cleanUp lock Nothing) >>= (@?= Right [(collection, Left problem)])
    listDirectory (directoryOf root) >>= (@?= names) . filter (/= "lock")

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

withDeleted :: (CollectionDirectory -> FilePath -> IO a) -> IO a
withDeleted use = withCollections $ \root target -> deleteStored (pathIn root) >> use root target
