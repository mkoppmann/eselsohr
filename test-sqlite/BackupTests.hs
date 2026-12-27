{- |
Module      : BackupTests
Description : Tests of copying a collection for a backup

How the command writes a backup, what a server can do meanwhile, and the lock of 'withSeparateBackup', which has no effect within one process, are tested in @test-app@.
-}
module BackupTests (backupTests) where

import CollectionFiles
import Control.Concurrent (threadDelay)
import Control.Monad (forM_)
import Data.Bits ((.&.))
import Data.ByteString qualified as ByteString
import Database (withConnection, withExclusiveTransaction, writeEarly)
import Eselsohr.SQLite (Connection, Only (..), Value (..))
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store.SQLite.Backup
import Eselsohr.Store.SQLite.Check (CopyError (..), checkCopy)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, OpenError (..))
import Paths (createLongDirectory)
import SqliteFixtures
import System.Directory (copyFile, listDirectory, removeFile)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (..), withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFdStatus, linkCount)
import System.Posix.IO (closeFd, handleToFd)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

backupTests :: TestTree
backupTests = testGroup "Backup" [copyTests, lockingTests, refusalTests]

------------------------------------------------------------------------
-- The copy
------------------------------------------------------------------------

copyTests :: TestTree
copyTests =
    testGroup
        "The copy"
        [ testCase "it contains every row, passes the check, and leaves all files as they were" . withStored $ \root stored -> do
            addFillers stored
            -- Without gaps in the row numbers, nobody would notice that the rebuild changes them.
            SQL.execute_ stored "DELETE FROM article WHERE rowid % 3 = 0"
            copyFile (pathIn root) (pathOf root otherCollection)

            backup <- keepingFiles root (withBackup (waitFor 0) root collection ByteString.hGetContents) >>= requireRight
            withFileOf backup $ \path -> do
                withBinaryFile path ReadMode (withFileAt path . checkCopy) >>= (@?= Right (Right collection))
                expected <- rows stored
                withConnection path rows >>= assertSame expected
        , testCase "it contains nothing of deleted articles and links" . withStored $ \root stored -> do
            -- Some systems build SQLite with this setting turned on.
            SQL.execute_ stored "PRAGMA secure_delete = OFF"
            addFillers stored
            let tokenHash = "The hash of a revoked bearer has "
            SQL.execute_ stored "INSERT INTO article_tag SELECT id, 'deleted tag' FROM article WHERE title LIKE 'Filler%'"
            SQL.execute stored "INSERT INTO capability SELECT zeroblob(16), ?, id, NULL, 0, 1, 'Deleted link', NULL, NULL FROM capability WHERE parent_id IS NULL" (Only (ByteString.take 32 tokenHash))
            SQL.execute_ stored "DELETE FROM capability WHERE petname = 'Deleted link'"
            SQL.execute_ stored "DELETE FROM article WHERE title LIKE 'Filler%'"

            let remains = ["Filler", "https://example.com/filler", "deleted tag", "Deleted link", ByteString.drop 8 (ByteString.take 32 tokenHash)]
                foundIn bytes = filter (`ByteString.isInfixOf` bytes) remains
            ByteString.readFile (pathIn root) >>= (@?= remains) . foundIn
            withBackup (waitFor 0) root collection ByteString.hGetContents >>= requireRight >>= (@?= []) . foundIn
        , testCase "it belongs to a file without a name that only its owner could open" . withStored $ \root _ -> do
            before <- listDirectory (directoryOf root)
            result <- withBackup (waitFor 0) root collection $ \copy -> do
                listDirectory (directoryOf root) >>= (@?= before)
                descriptor <- handleToFd copy
                status <- getFdStatus descriptor
                closeFd descriptor
                pure (linkCount status, fileMode status .&. 0o777)
            result @?= Right (0, 0o600)
        , testCase "an interrupted write is undone first" . withStored $ \root stored -> do
            addFillers stored
            expected <- rows stored
            original <- ByteString.readFile (pathIn root)
            withInterruptedWrite root stored $ \other -> do
                backup <- withBackup (waitFor 0) other collection ByteString.hGetContents >>= requireRight
                withFileOf backup $ \copy -> withConnection copy rows >>= assertSame expected
                contents other >>= assertSame [(pathIn other, original)]
        , testCase "a separate one contains every row too, and changes neither directory" . withStored $ \root stored -> do
            addFillers stored
            expected <- rows stored
            -- A write that was interrupted before it changed the file can leave such a journal.
            forM_ ["", ByteString.replicate 512 0] $ \journal -> withSystemTempDirectory "eselsohr-separate" $ \temporary -> do
                ByteString.writeFile (pathIn root <> "-journal") journal
                backup <- keepingFiles root (withSeparateBackup (osPath temporary) (waitFor 0) root collection ByteString.hGetContents) >>= requireRight
                withFileOf backup $ \copy -> withConnection copy rows >>= assertSame expected
                listDirectory temporary >>= (@?= [])
        , testCase "a separate one refuses an interrupted write until it is undone" . withStored $ \root stored -> do
            addFillers stored
            withInterruptedWrite root stored $ \other -> withSystemTempDirectory "eselsohr-separate" $ \temporary -> do
                let separate = withSeparateBackup (osPath temporary) (waitFor 0) other collection (const (pure ()))
                keepingFiles other separate >>= (@?= Left Interrupted)
                withBackup (waitFor 0) other collection (const (pure ())) >>= (@?= Right ())
                separate >>= (@?= Right ())
        ]

------------------------------------------------------------------------
-- Locking
------------------------------------------------------------------------

lockingTests :: TestTree
lockingTests =
    testGroup
        "Locking"
        [ testCase "nothing locks the collection while the copy is used, not even for another backup" . withStored $ \root stored -> do
            ByteString.writeFile (directoryOf root </> "backupAbc123.tmp") ""
            result <- keepingFiles root . withBackup (waitFor 0) root collection $ \first -> do
                withExclusiveTransaction stored (pure ())
                second <- withBackup (waitFor 0) root collection ByteString.hGetContents
                (== second) . Right <$> ByteString.hGetContents first
            result @?= Right True
        , testCase "a backup waits longer than a request" . withStored $ \root stored ->
            withLongLock stored "BEGIN EXCLUSIVE" (withBackup (waitFor 5) root collection (const (pure ()))) >>= (@?= Right ())
        , testCase "a backup waits for the end of a change whose journal looks like the one of an interrupted write" . withStored $ \root stored -> do
            -- The journal is complete before the change locks out readers if SQLite doesn’t synchronize it.
            SQL.execute_ stored "PRAGMA synchronous = OFF"
            SQL.execute_ stored "BEGIN IMMEDIATE"
            SQL.execute_ stored "UPDATE article SET revision = revision + 1"
            withBackup (waitFor 0) root collection (const (pure ())) >>= (@?= Left Interrupted)
            result <- blockedUntil (threadDelay 100000 >> commitWhileWaiting stored) (withBackup (waitFor 5) root collection (const (pure ())))
            result @?= Right ()
        ]

------------------------------------------------------------------------
-- Refusals
------------------------------------------------------------------------

refusalTests :: TestTree
refusalTests =
    testGroup
        "Refusals"
        [ refused "a missing collection" (NotOpened Missing) removeFile
        , refused "a collection with another identity" (NotOpened InvalidMetadata) (setIdentity otherCollection)
        , refused "a newer schema version" (NotOpened UnsupportedSchema) (change ["PRAGMA user_version = 2"])
        , refused "a write-ahead log" (Refused UnsupportedJournal) (change ["PRAGMA journal_mode = WAL"])
        , refused "other definitions" (Refused ForeignSchema) (change ["CREATE VIEW additional AS SELECT * FROM article"])
        , refused "a deleted collection" (Refused Deleted) deleteStored
        , refused "a violated constraint" (Refused Damaged) (change ["PRAGMA ignore_check_constraints = ON", "UPDATE article SET state = 'other'"])
        , -- The rebuild would leave out the wrong number of free pages, and then nothing would show the damage.
          refused "damage that disappears when the copy is rebuilt" (Refused Damaged) $ \path -> do
            bytes <- ByteString.readFile path
            ByteString.writeFile path (replaceByte 39 1 bytes)
        , -- SQLite reads the missing bytes as zeros, so that the copy is complete, but contains another time for this article.
          testCase "a file without the last bytes of an article" . withDirectory $ \_ root -> do
            bytes <- filledCollection
            forM_ [1 .. 8] $ \missing -> do
                ByteString.writeFile (pathIn root) (ByteString.dropEnd missing bytes)
                keepingFiles root (withBackup (waitFor 0) root collection unexpected) >>= (@?= Left (Refused WrongLength))
                withSystemTempDirectory "eselsohr-separate" $ \temporary ->
                    withSeparateBackup (osPath temporary) (waitFor 0) root collection unexpected >>= (@?= Left (Refused WrongLength))
        , refused "a file that is longer than its header says" (Refused WrongLength) (`ByteString.appendFile` ByteString.replicate 512 0)
        , -- The refusal has another reason than the length of the file, which is shorter than the collection here.
          testCase "a write-ahead log that contains the newest pages" . withStored $ \root stored -> do
            _ <- SQL.query_ stored "PRAGMA journal_mode = WAL" :: IO [[Value]]
            addFillers stored
            withBackup (waitFor 0) root collection unexpected >>= (@?= Left (Refused UnsupportedJournal))
        , testCase "a collection that stays blocked" . withStored $ \root stored -> do
            keepingFiles root $ do
                SQL.execute_ stored "BEGIN EXCLUSIVE"
                withBackup (waitFor 0.1) root collection unexpected >>= (@?= Left (NotOpened Busy))
        , testCase "a missing directory for the copy" . withStored $ \root _ ->
            withSeparateBackup (osPath (directoryOf root </> "missing")) (waitFor 0) root collection unexpected >>= (@?= Left NotCopied)
        , testCase "a path that is too long, where no empty file stays behind" . withStored $ \root _ -> do
            long <- createLongDirectory 1010 (directoryOf root)
            withSeparateBackup (osPath long) (waitFor 0) root collection unexpected >>= (@?= Left NotCopied)
            listDirectory long >>= (@?= [])
        ]
  where
    refused :: String -> BackupError -> (FilePath -> IO ()) -> TestTree
    refused name expected prepare = testCase name . withStoredFile $ \root -> do
        prepare (pathIn root)
        keepingFiles root $ do
            withBackup (waitFor 0) root collection unexpected >>= (@?= Left expected)
            withSystemTempDirectory "eselsohr-separate" $ \temporary -> do
                withSeparateBackup (osPath temporary) (waitFor 0) root collection unexpected >>= (@?= Left (inCopy expected))
                listDirectory temporary >>= (@?= [])

    inCopy = \case
        NotOpened InvalidMetadata -> Refused InvalidIdentity
        NotOpened UnsupportedSchema -> Refused UnsupportedVersion
        err -> err

    unexpected :: Handle -> IO ()
    unexpected _ = assertFailure "there is a backup"

------------------------------------------------------------------------
-- An interrupted write
------------------------------------------------------------------------

-- | Supply another directory with a copy of this collection from the middle of a write.
withInterruptedWrite :: CollectionDirectory -> Connection -> (CollectionDirectory -> IO a) -> IO a
withInterruptedWrite root stored use = withDirectory $ \_ other -> do
    duringWrite stored "UPDATE article SET title = 'Changed ' || title" $ do
        writeEarly stored
        forM_ ["", "-journal"] $
            \suffix -> copyFile (pathIn root <> suffix) (pathIn other <> suffix)
    [original, changed] <- mapM (ByteString.readFile . pathIn) [root, other]
    assertBool "the write changed nothing yet" (changed /= original)
    use other
