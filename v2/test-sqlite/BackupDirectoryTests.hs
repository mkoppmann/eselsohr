{- |
Module      : BackupDirectoryTests
Description : Tests of storing backups and deleting old ones

The tests of whole runs use a directory with two filled collections, another one for the backups, and a clock that always shows the same time.
The files that they place there before a run contain their own names, so that a changed one is noticed.
What the command prints is tested in @ExecutableTests@ of the web suite.
-}
module BackupDirectoryTests (backupDirectoryTests, withCollections) where

import BackupTests (withStoredFile)
import Control.Exception (IOException, try)
import Control.Monad (forM, forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder (byteString, toLazyByteString, word32BE)
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as Lazy
import Data.Either (isLeft)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (isInfixOf, sort, sortOn)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime, addUTCTime, nominalDay)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Database.SQLite.Simple (Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Id (CollectionId, renderCollectionId)
import Eselsohr.Store.SQLite.Backup (BackupError (..))
import Eselsohr.Store.SQLite.BackupDirectory
import Eselsohr.Store.SQLite.Check (CopyError (..), checkCopy)
import Eselsohr.Store.SQLite.Codec (toCollectionBytes)
import Eselsohr.Store.SQLite.Delete (deleteCollection)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, OpenError (..), collectionPath, withExistingFile)
import LinkTree (bearerOf)
import Numeric.Natural (Natural)
import SqliteFixtures
import System.Directory (copyFile, createDirectory, listDirectory, removeFile, renameDirectory, setModificationTime)
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (..), hClose, openFile, withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink, fileMode, getFileStatus)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, chooseInteger, elements, forAll, frequency, listOf, testProperty, (===))

backupDirectoryTests :: TestTree
backupDirectoryTests = testGroup "Directory of backups" [nameTests, choiceTests, runTests]

------------------------------------------------------------------------
-- Names
------------------------------------------------------------------------

nameTests :: TestTree
nameTests =
    testGroup
        "Names"
        [ testCase "a name contains the collection and the time in UTC" $ do
            backupFileName (BackupFile collection now Complete) @?= "123e4567-e89b-42d3-a456-426614174000.2026-12-25T20-14-01Z.sqlite"
            backupFileName (BackupFile collection now Incomplete) @?= "123e4567-e89b-42d3-a456-426614174000.2026-12-25T20-14-01Z.tmp"
            -- A fraction of a second is left out, so that the backup isn’t from the future.
            backupFileName (BackupFile collection (addUTCTime 0.9 now) Complete) @?= backupFileName (BackupFile collection now Complete)
        , testProperty "every name is read back" . forAll someFiles $ \files ->
            map (parseBackupFileName . backupFileName) files === map Just files
        , testCase "other names are none" . forM_ foreignNames $ \name ->
            (name, parseBackupFileName name) @?= (name, Nothing)
        ]

-- | Names that somebody else gave, most of which look almost like one of a backup.
foreignNames :: [FilePath]
foreignNames =
    [ ""
    , "lock"
    , identifier <> ".sqlite"
    , identifier <> ".2026-11-01T00-00-00Z"
    , identifier <> ".2026-11-01T00-00-00Z.sqlite-journal"
    , identifier <> ".2026-11-01T00-00-00Z.sqlite.old"
    , identifier <> ".2026-11-01T00-00-00Z.old.sqlite"
    , identifier <> ".2026-11-01T00-00-00Z.SQLITE"
    , identifier <> ".2026-11-01T00-00-00Z.sqlite "
    , identifier <> ".2026-11-01T00-00-00.sqlite"
    , identifier <> ".2026-11-01T00:00:00Z.sqlite"
    , identifier <> ".2026-11-01.sqlite"
    , identifier <> ".2026-11-1T00-00-00Z.sqlite"
    , identifier <> ".2026-11-31T00-00-00Z.sqlite"
    , identifier <> ".02026-11-01T00-00-00Z.sqlite"
    , identifier <> ". 2026-11-01T00-00-00Z.sqlite"
    , "copy of " <> identifier <> ".2026-11-01T00-00-00Z.sqlite"
    , -- On another day, because macOS ignores the case of names.
      "123E4567-E89B-42D3-A456-426614174000.2026-11-02T00-00-00Z.sqlite"
    ]
  where
    identifier = Text.unpack (renderCollectionId collection)

------------------------------------------------------------------------
-- The choice of old backups
------------------------------------------------------------------------

choiceTests :: TestTree
choiceTests =
    testGroup
        "The choice of old backups"
        [ testProperty "at most two old ones go, those that stay are newer, and the oldest of them is from before the last 30 days" . forAll someFiles $ \files ->
            case outdated now days Nothing files of
                Left problem -> problem == WrongBackupTime && any ((> now) . begun) files
                Right chosen ->
                    let gone = timesOf Complete chosen
                        kept = filter (`notElem` gone) (timesOf Complete files)
                     in all ((<= now) . begun) files
                            && all ((< cutoff) . begun) chosen
                            && length gone <= 2
                            && and [old < new | old <- gone, new <- kept]
                            && (null gone || any (< cutoff) kept)
        , testProperty "repeated runs leave the backups of the last 30 days and the last one before them" . forAll (filter ((<= now) . begun) <$> someFiles) $ \files ->
            let complete = timesOf Complete files
                (before, after) = span (< cutoff) complete
             in repeated files === drop (length before - 1) before <> after
        , testCase "the newest backup of a deleted collection goes once the deletion is old too" $ do
            let only = [daysAgo 50]
            outdated now days (Just (begun (daysAgo 29))) only @?= Right []
            outdated now days (Just (begun (daysAgo 31))) only @?= Right only
        , testCase "a deletion before the last backup or in the future keeps all of them" . forM_ [51, -1] $ \number ->
            outdated now days (Just (begun (daysAgo number))) [daysAgo 60, daysAgo 50] @?= Left WrongDeletionTime
        , testCase "incomplete files neither count as the newest nor toward the limit" $ do
            let incomplete = map ((\file -> file{completeness = Incomplete}) . daysAgo) [31, 32, 33, 2]
            outdated now days Nothing (map daysAgo [40, 39, 38, 37] <> incomplete) @?= Right (take 3 incomplete <> map daysAgo [40, 39])
            outdated now days Nothing (daysAgo 40 : incomplete) @?= Right (take 3 incomplete)
        , testCase "a single file from the future keeps all others" $
            outdated now days Nothing [daysAgo 50, daysAgo 40, daysAgo 1, daysAgo (-1)] @?= Left WrongBackupTime
        ]
  where
    timesOf kind files = sort [begun file | file <- files, completeness file == kind]
    -- As many runs as there are files are enough for all of them.
    repeated files = timesOf Complete (iterate again files !! length files)
    again files = either (const files) (\chosen -> filter (`notElem` chosen) files) (outdated now days Nothing files)

------------------------------------------------------------------------
-- Whole runs
------------------------------------------------------------------------

runTests :: TestTree
runTests =
    testGroup
        "Whole runs"
        [ testCase "each run stores a backup of every collection that a restore accepts" . withCollections $ \root target -> do
            before <- mapM (Char8.readFile . collectionPath root) [collection, otherCollection]
            forM_ [now, addUTCTime 86400 now] $ \time -> runAt time root target >>= (@?= Just [])

            files <- sort <$> listDirectory target
            files @?= sort [backupFileName (BackupFile stored time Complete) | stored <- [collection, otherCollection], time <- [now, addUTCTime 86400 now]]
            forM_ files $ \name -> do
                let path = target </> name
                checked <- withBinaryFile path ReadMode (withExistingFile path . checkCopy)
                checked @?= Right (maybe (Left NotDatabase) (Right . backedUp) (parseBackupFileName name))
                mode <- fileMode <$> getFileStatus path
                mode @?= 0o100600
            mapM (Char8.readFile . collectionPath root) [collection, otherCollection] >>= assertSame before
        , testCase "a backup is deleted once the next one is older than 30 days" . withCollections $ \root target -> do
            place target [daysAgo 32, daysAgo 31, daysAgo 29, (daysAgo 31){completeness = Incomplete}, (daysAgo 1){completeness = Incomplete}]
            runAt now root target >>= (@?= Just [])
            remaining target >>= (@?= [daysAgo 31, daysAgo 29, (daysAgo 1){completeness = Incomplete}, daysAgo 0])
        , testCase "after a long pause, the last backup from before stays" . withCollections $ \root target -> do
            place target (map daysAgo [62, 61])
            runAt now root target >>= (@?= Just [])
            remaining target >>= (@?= map daysAgo [61, 0])
        , testCase "another number of days" . withCollections $ \root target -> do
            place target [daysAgo 4, daysAgo 3, daysAgo 1]
            backUpAll (pure now) 0 2 root target >>= (@?= Just [])
            remaining target >>= (@?= [daysAgo 3, daysAgo 1, daysAgo 0])
        , testCase "a damaged collection keeps all backups, and the other one gets a new one" . withCollections $ \root target -> do
            SQL.withConnection (collectionPath root collection) $ \connection -> SQL.execute_ connection "CREATE VIEW additional AS SELECT * FROM article"
            place target (map daysAgo [33, 32, 31])
            runAt now root target >>= (@?= Just [(collection, NotBackedUp (Refused ForeignSchema))])
            remaining target >>= (@?= map daysAgo [33, 32, 31])
            remainingOf otherCollection target >>= (@?= [now])
        , testCase "a journal that names a backup as part of the same write doesn’t delete it" . withCollections $ \root target -> do
            place target [daysAgo 2, daysAgo 1]
            let path = collectionPath root collection
            Char8.readFile path >>= Char8.writeFile (path <> "-journal") . journalNaming (target </> backupFileName (daysAgo 1))
            finished <- runAt now root target
            remaining target >>= (@?= [daysAgo 2, daysAgo 1])
            finished @?= Just [(collection, NotBackedUp Interrupted)]
            remainingOf otherCollection target >>= (@?= [now])
        , testCase "a missing collection keeps all backups" . withCollections $ \root target -> do
            removeFile (collectionPath root collection)
            place target (map daysAgo [33, 32, 31])
            runAt now root target >>= (@?= Just [(collection, NotBackedUp (NotOpened Missing))])
            remaining target >>= (@?= map daysAgo [33, 32, 31])
            remainingOf otherCollection target >>= (@?= [now])
        , testCase "a deleted collection keeps its last backup for 30 days after the deletion" . withCollections $ \root target -> do
            deleted <- withExistingFile (collectionPath root collection) $ \connection -> deleteCollection connection (bearerOf 1) (pure now)
            deleted @?= Right (Right ())
            setModificationTime (collectionPath root collection) (begun (daysAgo 1))
            place target (map daysAgo [33, 32])
            let inDays number = addUTCTime (number * nominalDay) now

            runAt now root target >>= (@?= Just [])
            remaining target >>= (@?= [daysAgo 32])
            runAt (inDays 28) root target >>= (@?= Just [])
            remaining target >>= (@?= [daysAgo 32])
            runAt (inDays 30) root target >>= (@?= Just [])
            remaining target >>= (@?= [])
        , testCase "a collection that is deleted during the run keeps its backup" . withCollections $ \root target -> do
            removeFile (collectionPath root otherCollection)
            deleted <- withExistingFile (collectionPath root collection) $ \connection -> deleteCollection connection (bearerOf 1) (pure now)
            deleted @?= Right (Right ())
            setModificationTime (collectionPath root collection) (addUTCTime 5 now)
            place target [daysAgo 1]
            clock <- newIORef now
            backUpAll (atomicModifyIORef' clock (\time -> (addUTCTime 10 time, time))) 0 days root target >>= (@?= Just [])
            remaining target >>= (@?= [daysAgo 1])
        , testCase "the deletion of another collection, whose file has this name, keeps all backups" . withCollections $ \root target -> do
            deleted <- withExistingFile (collectionPath root collection) $ \connection -> deleteCollection connection (bearerOf 1) (pure now)
            deleted @?= Right (Right ())
            setIdentity (collectionPath root collection) otherCollection
            setModificationTime (collectionPath root collection) (begun (daysAgo 31))
            place target [daysAgo 32]
            runAt now root target >>= (@?= Just [(collection, NotBackedUp (Refused InvalidIdentity))])
            remaining target >>= (@?= [daysAgo 32])
        , testCase "a clock that jumps ahead costs two backups, and is reported once it is right" . withCollections $ \root target -> do
            place target (map daysAgo [5, 4 .. 1])
            let ahead = addUTCTime (365 * nominalDay) now
                left = map daysAgo [3, 2, 1] <> [BackupFile collection ahead Complete]
            runAt ahead root target >>= (@?= Just [])
            remaining target >>= (@?= left)
            runAt now root target >>= (@?= Just [(collection, WrongBackupTime), (otherCollection, WrongBackupTime)])
            remaining target >>= (@?= sortOn begun (daysAgo 0 : left))
        , testCase "nothing else in the directory is changed" . withCollections $ \root target -> do
            let names = filter (/= "") foreignNames
            forM_ names $ \name -> Char8.writeFile (target </> name) (Char8.pack name)
            createDirectory (target </> "directory")
            runAt now root target >>= (@?= Just [])
            forM_ names $ \name -> Char8.readFile (target </> name) >>= (@?= Char8.pack name)
            listDirectory target >>= (@?= length names + 3) . length
        , testCase "a name that is already taken keeps its file, and the old backups stay" . forM_ [Complete, Incomplete] $ \kind -> withCollections $ \root target -> do
            place target [daysAgo 41, daysAgo 40, (daysAgo 0){completeness = kind}]
            before <- sort <$> listDirectory target
            runAt now root target >>= (@?= Just [(collection, FileNotWritten)])
            after <- filter (not . isInfixOf (Text.unpack (renderCollectionId otherCollection))) . sort <$> listDirectory target
            after @?= before
            forM_ after $ \name -> Char8.readFile (target </> name) >>= (@?= Char8.pack name)
        , testCase "a link in the place of a backup is removed, and its target stays" . withCollections $ \root target -> do
            let precious = target </> "precious"
            Char8.writeFile precious "precious"
            createSymbolicLink precious (target </> backupFileName (daysAgo 32))
            place target [daysAgo 31]
            runAt now root target >>= (@?= Just [])
            remaining target >>= (@?= [daysAgo 31, daysAgo 0])
            Char8.readFile precious >>= (@?= "precious")
        , testCase "an old backup that can’t be deleted is reported" . withCollections $ \root target -> do
            createDirectory (target </> backupFileName (daysAgo 32))
            place target [daysAgo 31]
            runAt now root target >>= (@?= Just [(collection, NotDeleted)])
            remaining target >>= (@?= map daysAgo [32, 31, 0])
        , testCase "a missing directory is an error" . withCollections $ \root target ->
            runAt now root (target </> "missing") >>= (@?= Nothing)
        , testCase "a missing directory of the collections is an error" . withCollections $ \root target -> do
            renameDirectory (takeDirectory (collectionPath root collection)) (target </> "moved")
            runAt now root target >>= (@?= Nothing)
        , testCase "a copy that can’t be read completely leaves no file" . withSystemTempDirectory "eselsohr-backups" $ \target -> do
            copy <- openFile "/dev/null" ReadMode
            hClose copy
            stored <- try @IOException (storeFile (target </> "complete") (target </> "incomplete") copy)
            isLeft stored @?= True
            listDirectory target >>= (@?= [])
        ]
  where
    runAt time = backUpAll (pure time) 0 days
    place target files = forM_ files $ \file -> Char8.writeFile (target </> backupFileName file) (Char8.pack (backupFileName file))
    remaining target = sortOn begun . filter ((== collection) . backedUp) <$> backupsIn target
    remainingOf owner target = map begun . filter ((== owner) . backedUp) <$> backupsIn target
    backupsIn target = concatMap (maybe [] pure . parseBackupFileName) <$> listDirectory target

-- | Supply a directory with two filled collections and an empty one for backups.
withCollections :: (CollectionDirectory -> FilePath -> IO a) -> IO a
withCollections use = withStoredFile $ \_ root -> do
    let path = collectionPath root otherCollection
    copyFile (collectionPath root collection) path
    setIdentity path otherCollection
    withSystemTempDirectory "eselsohr-backups" (use root)

setIdentity :: FilePath -> CollectionId -> IO ()
setIdentity path identity = SQL.withConnection path $ \connection ->
    SQL.execute connection "UPDATE collection_meta SET collection_id = ?" (Only (valid (toCollectionBytes identity)))

{- | The journal of an interrupted write to this database and others, which names the file that lists their journals.
SQLite deletes this file once no journal needs it anymore. The format is described at <https://www.sqlite.org/fileformat2.html#the_rollback_journal>.
-}
journalNaming :: FilePath -> ByteString -> ByteString
journalNaming path database = Lazy.toStrict . toLazyByteString $ header <> padding <> trailer
  where
    magic = byteString (ByteString.pack [0xd9, 0xd5, 0x05, 0xf9, 0x20, 0xa1, 0x63, 0xd7])
    pageSize = sum (zipWith (*) [256, 1] (map fromIntegral (ByteString.unpack (ByteString.take 2 (ByteString.drop 16 database)))))
    pages = fromIntegral (ByteString.length database) `div` pageSize
    -- No records, no nonce, the length of the database, and the lengths of a sector and a page.
    header = magic <> foldMap word32BE [0, 0, pages, 512, pageSize]
    padding = byteString (ByteString.replicate (512 - 28) 0)
    name = encodeUtf8 (Text.pack path)
    trailer = word32BE (0x40000000 `div` pageSize + 1) <> byteString name <> foldMap word32BE [fromIntegral (ByteString.length name), sum (map fromIntegral (ByteString.unpack name))] <> magic

------------------------------------------------------------------------
-- Files and times
------------------------------------------------------------------------

now, cutoff :: UTCTime
now = posixSecondsToUTCTime 1798229641
cutoff = addUTCTime (-(30 * nominalDay)) now

days :: Natural
days = 30

daysAgo :: Integer -> BackupFile
daysAgo number = BackupFile collection (addUTCTime (negate (fromInteger number * nominalDay)) now) Complete

-- | Files of one collection with different names, from the last 60 days or, in some cases, from the future.
someFiles :: Gen [BackupFile]
someFiles = do
    earliest <- frequency [(4, pure 0), (1, pure (-86400))]
    seconds <- listOf (chooseInteger (earliest, 60 * 86400))
    forM (Set.toList (Set.fromList seconds)) $ \ago ->
        BackupFile collection (addUTCTime (negate (fromInteger ago)) now) <$> elements [Complete, Complete, Complete, Incomplete]
