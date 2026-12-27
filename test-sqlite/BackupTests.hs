{- |
Module      : BackupTests
Description : Tests of copying a collection for a backup

How the command writes a backup, what a server can do meanwhile, and the lock of 'withSeparateBackup', which has no effect within one process, are tested in @ExecutableTests@ of the web suite.
-}
module BackupTests
    ( backupTests
    , withStored
    , withStoredFile
    , fill
    , rows
    , contents
    ) where

import CheckTests (filledCollection)
import Control.Concurrent (threadDelay)
import Control.Monad (forM, forM_)
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List (sort)
import Database.SQLite.Simple (Connection, Only (..), SQLData (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Store.SQLite.Backup
import Eselsohr.Store.SQLite.Check (CopyError (..), checkCopy)
import Eselsohr.Store.SQLite.Codec (toCollectionBytes)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, OpenError (..), Wait (..), mkCollectionDirectory, requestWait)
import LinkTree (withTree)
import SqliteFixtures
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, listDirectory, removeFile)
import System.FilePath (takeDirectory, (</>))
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
        [ testCase "it contains every row, passes the check, and leaves all files as they were" . withStored $ \directory root stored -> do
            fill stored
            -- Without gaps in the row numbers, nobody would notice that the rebuild changes them.
            SQL.execute_ stored "DELETE FROM article WHERE rowid % 3 = 0"
            copyFile (pathOf root collection) (pathOf root otherCollection)
            before <- contents directory

            backup <- withBackup (waitFor 0) root collection ByteString.hGetContents >>= requireRight
            contents directory >>= assertSame before
            withFile backup $ \path -> do
                withBinaryFile path ReadMode (withFileAt path . checkCopy) >>= (@?= Right (Right collection))
                expected <- rows stored
                SQL.withConnection path rows >>= assertSame expected
        , testCase "it contains nothing of deleted articles and links" . withStored $ \_ root stored -> do
            fill stored
            let tokenHash = "The hash of a revoked bearer has "
            SQL.execute_ stored "INSERT INTO article_tag SELECT id, 'deleted tag' FROM article WHERE title LIKE 'Filler%'"
            SQL.execute stored "INSERT INTO capability SELECT zeroblob(16), ?, id, NULL, 0, 1, 'Deleted link', NULL, NULL FROM capability WHERE parent_id IS NULL" (Only (ByteString.take 32 tokenHash))
            SQL.execute_ stored "DELETE FROM capability WHERE petname = 'Deleted link'"
            SQL.execute_ stored "DELETE FROM article WHERE title LIKE 'Filler%'"

            let remains = ["Filler", "https://example.com/filler", "deleted tag", "Deleted link", ByteString.drop 8 (ByteString.take 32 tokenHash)]
                foundIn bytes = filter (`ByteString.isInfixOf` bytes) remains
            ByteString.readFile (pathOf root collection) >>= (@?= remains) . foundIn
            withBackup (waitFor 0) root collection ByteString.hGetContents >>= requireRight >>= (@?= []) . foundIn
        , testCase "it belongs to a file without a name that only its owner could open" . withStored $ \directory root _ -> do
            before <- listDirectory directory
            result <- withBackup (waitFor 0) root collection $ \copy -> do
                listDirectory directory >>= (@?= before)
                descriptor <- handleToFd copy
                status <- getFdStatus descriptor
                closeFd descriptor
                pure (linkCount status, fileMode status .&. 0o777)
            result @?= Right (0, 0o600)
        , testCase "an interrupted write is undone first" . withStored $ \directory root stored -> do
            fill stored
            expected <- rows stored
            original <- ByteString.readFile (pathOf root collection)
            withInterruptedWrite directory root stored $ \interrupted other -> do
                backup <- withBackup (waitFor 0) other collection ByteString.hGetContents >>= requireRight
                withFile backup $ \copy -> SQL.withConnection copy rows >>= assertSame expected
                contents interrupted >>= assertSame [(pathOf other collection, original)]
        , testCase "a separate one contains every row too, and changes neither directory" . withStored $ \directory root stored -> do
            fill stored
            expected <- rows stored
            -- A write that was interrupted before it changed the file can leave such a journal.
            forM_ ["", ByteString.replicate 512 0] $ \journal -> withSystemTempDirectory "eselsohr-separate" $ \temporary -> do
                ByteString.writeFile (pathOf root collection <> "-journal") journal
                before <- contents directory
                backup <- withSeparateBackup (osPath temporary) (waitFor 0) root collection ByteString.hGetContents >>= requireRight
                withFile backup $ \copy -> SQL.withConnection copy rows >>= assertSame expected
                listDirectory temporary >>= (@?= [])
                contents directory >>= assertSame before
        , testCase "a separate one refuses an interrupted write until it is undone" . withStored $ \directory root stored -> do
            fill stored
            withInterruptedWrite directory root stored $ \interrupted other -> withSystemTempDirectory "eselsohr-separate" $ \temporary -> do
                before <- contents interrupted
                let separate = withSeparateBackup (osPath temporary) (waitFor 0) other collection (const (pure ()))
                separate >>= (@?= Left Interrupted)
                contents interrupted >>= assertSame before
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
        [ testCase "nothing locks the collection while the copy is used, not even for another backup" . withStored $ \directory root stored -> do
            ByteString.writeFile (directory </> "backupAbc123.tmp") ""
            before <- contents directory
            result <- withBackup (waitFor 0) root collection $ \first -> do
                SQL.withExclusiveTransaction stored (pure ())
                second <- withBackup (waitFor 0) root collection ByteString.hGetContents
                (== second) . Right <$> ByteString.hGetContents first
            result @?= Right True
            contents directory >>= assertSame before
        , testCase "a backup waits longer than a request" . withStored $ \_ root stored -> do
            SQL.execute_ stored "BEGIN EXCLUSIVE"
            let release = threadDelay (ceiling (1.4 * waitSeconds requestWait * 1000000)) >> SQL.execute_ stored "ROLLBACK"
            result <- blockedUntil release (withBackup (waitFor 5) root collection (const (pure ())))
            result @?= Right ()
        , testCase "a backup waits for the end of a change whose journal looks like the one of an interrupted write" . withStored $ \_ root stored -> do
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
        [ refused "a missing collection" (NotOpened Missing) (removeFile . pathIn)
        , refused "a collection with another identity" (NotOpened InvalidMetadata) $ \root -> do
            identity <- requireRight (toCollectionBytes otherCollection)
            SQL.withConnection (pathIn root) $ \connection -> SQL.execute connection "UPDATE collection_meta SET collection_id = ?" (Only identity)
        , refused "a newer schema version" (NotOpened UnsupportedSchema) (changing "PRAGMA user_version = 2")
        , refused "a write-ahead log" (Refused UnsupportedJournal) (changing "PRAGMA journal_mode = WAL")
        , refused "other definitions" (Refused ForeignSchema) (changing "CREATE VIEW additional AS SELECT * FROM article")
        , refused "a deleted collection" (Refused Deleted) $ \root ->
            forM_ ["DELETE FROM capability_permission", "DELETE FROM capability", "DELETE FROM article_tag", "DELETE FROM article"] (`changing` root)
        , refused "a violated constraint" (Refused Damaged) $ \root -> SQL.withConnection (pathIn root) $ \connection -> do
            SQL.execute_ connection "PRAGMA ignore_check_constraints = ON"
            SQL.execute_ connection "UPDATE article SET state = 'other'"
        , -- The rebuild would leave out the wrong number of free pages, and then nothing would show the damage.
          refused "damage that disappears when the copy is rebuilt" (Refused Damaged) $ \root -> do
            bytes <- ByteString.readFile (pathIn root)
            ByteString.writeFile (pathIn root) (replaceByte 39 1 bytes)
        , -- SQLite reads the missing bytes as zeros, so that the copy is complete, but contains another time for this article.
          testCase "a file without the last bytes of an article" . withDirectory $ \directory root -> do
            bytes <- filledCollection
            forM_ [1 .. 8] $ \missing -> do
                ByteString.writeFile (pathIn root) (ByteString.dropEnd missing bytes)
                before <- contents directory
                withBackup (waitFor 0) root collection unexpected >>= (@?= Left (Refused WrongLength))
                contents directory >>= assertSame before
                withSystemTempDirectory "eselsohr-separate" $ \temporary ->
                    withSeparateBackup (osPath temporary) (waitFor 0) root collection unexpected >>= (@?= Left (Refused WrongLength))
        , refused "a file that is longer than its header says" (Refused WrongLength) (\root -> ByteString.appendFile (pathIn root) (ByteString.replicate 512 0))
        , -- The refusal has another reason than the length of the file, which is shorter than the collection here.
          testCase "a write-ahead log that contains the newest pages" . withStored $ \_ root stored -> do
            _ <- SQL.query_ stored "PRAGMA journal_mode = WAL" :: IO [[SQLData]]
            fill stored
            withBackup (waitFor 0) root collection unexpected >>= (@?= Left (Refused UnsupportedJournal))
        , testCase "a collection that stays blocked" . withStored $ \directory root stored -> do
            before <- contents directory
            SQL.execute_ stored "BEGIN EXCLUSIVE"
            withBackup (waitFor 0.1) root collection unexpected >>= (@?= Left (NotOpened Busy))
            contents directory >>= assertSame before
        , testCase "a missing directory for the copy" . withStored $ \directory root _ ->
            withSeparateBackup (osPath (directory </> "missing")) (waitFor 0) root collection unexpected >>= (@?= Left NotCopied)
        , testCase "a path that is too long for SQLite, where no empty file stays behind" . withStored $ \directory root _ -> do
            let long = foldl (</>) directory (replicate 3 (replicate 200 'x'))
            createDirectoryIfMissing True long
            withSeparateBackup (osPath long) (waitFor 0) root collection unexpected >>= (@?= Left NotCopied)
            listDirectory long >>= (@?= [])
        ]
  where
    pathIn root = pathOf root collection
    changing :: SQL.Query -> CollectionDirectory -> IO ()
    changing statement root = SQL.withConnection (pathIn root) $ \connection -> do
        _ <- SQL.query_ connection statement :: IO [[SQLData]]
        pure ()

    refused :: String -> BackupError -> (CollectionDirectory -> IO ()) -> TestTree
    refused name expected change = testCase name $ withStoredFile $ \directory root -> do
        change root
        before <- contents directory
        withBackup (waitFor 0) root collection unexpected >>= (@?= Left expected)
        contents directory >>= assertSame before
        withSystemTempDirectory "eselsohr-separate" $ \temporary -> do
            withSeparateBackup (osPath temporary) (waitFor 0) root collection unexpected >>= (@?= Left (inCopy expected))
            listDirectory temporary >>= (@?= [])
        contents directory >>= assertSame before

    inCopy = \case
        NotOpened InvalidMetadata -> Refused InvalidIdentity
        NotOpened UnsupportedSchema -> Refused UnsupportedVersion
        err -> err

    unexpected :: Handle -> IO ()
    unexpected _ = assertFailure "there is a backup"

------------------------------------------------------------------------
-- Stored collections
------------------------------------------------------------------------

withStored :: (FilePath -> CollectionDirectory -> Connection -> IO a) -> IO a
withStored use = withTree $ \stored -> do
    directory <- takeDirectory <$> databasePath stored
    root <- requireRight =<< mkCollectionDirectory (osPath directory)
    use directory root stored

-- | Like 'withStored', but without a connection, whose lock would hide the changes of others.
withStoredFile :: (FilePath -> CollectionDirectory -> IO a) -> IO a
withStoredFile use = do
    bytes <- withStored $ \_ root _ -> ByteString.readFile (pathOf root collection)
    withDirectory $ \directory root -> do
        ByteString.writeFile (pathOf root collection) bytes
        use directory root

-- | Supply another directory with a copy of this collection from the middle of a write.
withInterruptedWrite :: FilePath -> CollectionDirectory -> Connection -> (FilePath -> CollectionDirectory -> IO a) -> IO a
withInterruptedWrite directory root stored use = do
    let path = pathOf root collection
        interrupted = directory </> "interrupted"
    original <- ByteString.readFile path
    createDirectoryIfMissing False interrupted
    other <- requireRight =<< mkCollectionDirectory (osPath interrupted)

    -- With so little memory, SQLite writes changed pages to the file before the commit.
    SQL.execute_ stored "PRAGMA cache_size = 1"
    SQL.execute_ stored "BEGIN IMMEDIATE"
    SQL.execute_ stored "UPDATE article SET title = 'Changed ' || title"
    forM_ ["", "-journal"] $ \suffix -> copyFile (path <> suffix) (pathOf other collection <> suffix)
    SQL.execute_ stored "ROLLBACK"

    changed <- ByteString.readFile (pathOf other collection)
    assertBool "the write changed nothing yet" (changed /= original)
    use interrupted other

-- | Add articles for several pages, in another order than the one of their identifiers.
fill :: Connection -> IO ()
fill stored =
    SQL.execute_ stored $
        "WITH RECURSIVE numbered(n) AS (VALUES (60) UNION ALL SELECT n - 1 FROM numbered WHERE n > 1)"
            <> " INSERT INTO article (id, title, title_folded, url, state, created_at)"
            <> " SELECT unhex(printf('%012x40008%015x', n, n)), printf('Filler %d %0*d', n, 300, n), printf('Filler %d', n), printf('https://example.com/filler/%d', n), 'unread', n FROM numbered"

-- | All rows of all tables, with the numbers by which SQLite orders them.
rows :: Connection -> IO [[[SQLData]]]
rows connection =
    forM
        [ "SELECT rowid, * FROM collection_meta"
        , "SELECT rowid, * FROM article"
        , "SELECT * FROM article_tag"
        , "SELECT rowid, * FROM capability"
        , "SELECT rowid, * FROM capability_permission"
        ]
        (SQL.query_ connection)

-- | Every file in a directory with its bytes, except the lock, which GHC doesn’t open twice.
contents :: FilePath -> IO [(FilePath, ByteString)]
contents directory = do
    names <- filter (/= "lock") . sort <$> listDirectory directory
    concat
        <$> forM
            names
            ( \name -> do
                let path = directory </> name
                isFile <- doesFileExist path
                if isFile then (\bytes -> [(path, bytes)]) <$> ByteString.readFile path else pure []
            )

withFile :: ByteString -> (FilePath -> IO a) -> IO a
withFile bytes use = withDirectory $ \directory _ -> do
    let path = directory </> "copy.sqlite"
    ByteString.writeFile path bytes
    use path
