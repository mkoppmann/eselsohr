{- |
Module      : StoredBackupTests
Description : Tests of the command backup-all
-}
module StoredBackupTests (storedBackupTests) where

import Control.Monad (forM_, replicateM)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (toList)
import Data.List (nub, sort)
import Data.String (IsString (..))
import Data.Text qualified as Text
import Data.Time (addUTCTime, getCurrentTime, nominalDay)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Id (parseCollectionId)
import Eselsohr.Store.SQLite.Backup (lockShared)
import Eselsohr.Store.SQLite.BackupDirectory (BackupFile (..), Completeness (..), backupFileName, parseBackupFileName)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection)
import Executable
import Paths (filePath, osPath)
import RunningServer
import System.Directory (copyFile, createDirectory, listDirectory, removeFile, renameFile, setModificationTime)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (createNamedPipe, ownerExecuteMode, ownerModes, ownerReadMode, setFileMode, unionFileModes)
import System.Posix.IO (closeFd, defaultFileFlags, openFd)
import System.Posix.IO qualified as Posix
import System.Posix.User (getEffectiveUserID)
import System.Process (CreateProcess (..), proc, readCreateProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

storedBackupTests :: TestTree
storedBackupTests =
    testGroup
        "Storing backups of all collections"
        [ testCase "backups beside a server contain its articles and the current time" . withBackups $ \directory -> do
            owners <- replicateM 2 (createOwner directory)
            port <- freePort
            before <- getCurrentTime
            serving directory port $ do
                forM_ owners $ \owner -> add port owner "stored" >>= (@?= 303)
                backUpAll directory [] >>= (@?= silent)
            after <- getCurrentTime

            files <- listDirectory (backups directory)
            sort (map (backedUp . snd) (parsed files)) @?= sort (map bearerCollection owners)
            forM_ (parsed files) $ \(path, file) -> do
                titles (backups directory </> path) >>= (@?= ["stored"])
                assertBool path (addUTCTime (-1) before < begun file && begun file <= after)
        , testCase "backups are deleted after 30 days, or another number of days" . forM_ [([], [32, 31, 29], [31, 29]), ([], [32, 30.5, 29], [30.5, 29]), (["--days", "28"], [32, 31, 29], [29])] $ \(arguments, ages, left) -> withBackups $ \directory -> do
            owner <- createOwner directory
            time <- getCurrentTime
            let old number = nameOf (BackupFile (bearerCollection owner) (addUTCTime (negate (number * nominalDay)) time) Complete)
            forM_ ages $ \number -> writeFile (backups directory </> old number) ""
            backUpAll directory arguments >>= (@?= silent)
            files <- listDirectory (backups directory)
            (length files, all ((`elem` files) . old) left) @?= (length left + 1, True)
        , testCase "a problem is an error that names the collection, and the others get a backup" . withBackups $ \directory -> do
            [damaged, interrupted, piped, intact, ahead, stuck, taken] <- replicateM 7 (createOwner directory)
            time <- getCurrentTime
            change (storedPath directory damaged) newerSchema
            writeFile (storedPath directory interrupted <> "-journal") "unfinished"
            -- Nobody writes to this pipe, so the command must not wait for it.
            removeFile (storedPath directory piped)
            createNamedPipe (storedPath directory piped) ownerModes
            let file number owner = backups directory </> nameOf (BackupFile (bearerCollection owner) (addUTCTime (number * nominalDay) time) Complete)
                missing = backups directory </> someCollection <> ".2026-01-01T00-00-00Z.sqlite"
            mapM_ (`writeFile` "") [missing, file 1 ahead]
            createDirectory (file (-32) stuck)
            writeFile (file (-31) stuck) ""
            -- One of these names is that of the new backup.
            forM_ (map fromInteger [0 .. 60]) $ \second -> writeFile (file (second / 86400) taken) ""

            finished <- backUpAll directory []
            (finishedStatus finished, finishedOutput finished) @?= (ExitFailure 1, "")
            sort (Char8.lines (finishedErrors finished))
                @?= sort
                    [ "There is no new backup of collection " <> name damaged <> ". This version of Eselsohr does not support the schema version of the collection."
                    , "There is no new backup of collection " <> name interrupted <> ". A change of the collection was interrupted. To undo it, open the collection in the browser or back it up with the command backup."
                    , "There is no new backup of collection " <> name piped <> ". The file of the collection cannot be opened or read."
                    , "There are backups of collection " <> fromString someCollection <> ", but it has no file. If its owner deleted it or you removed it, move or delete all files with its name in the directory for the backups. Otherwise, restore the newest one, which also brings back links that were revoked since then."
                    , "There is a backup of collection " <> name ahead <> " from the future, so no old one was deleted. If the clock is right now, move the backups with a wrong time to another directory."
                    , "The old backups of collection " <> name stuck <> " could not be deleted."
                    , "There is no new backup of collection " <> name taken <> ". It could not be written to the directory for the backups. If another backup of it began in the same second, run the command again."
                    ]
            files <- listDirectory (backups directory)
            sort (nub (map (backedUp . snd) (parsed files))) @?= sort (map bearerCollection [intact, ahead, stuck, taken] <> toList (parseCollectionId (Text.pack someCollection)))

            runIn directory ["backup", identifierOf interrupted] >>= (@?= ExitSuccess) . finishedStatus
            again <- backUpAll directory []
            filter (name interrupted `Char8.isInfixOf`) (Char8.lines (finishedErrors again)) @?= []
        , testCase "the command in the message corrects a deletion with a wrong time" . withBackups $ \directory -> do
            owner <- createOwner directory
            time <- getCurrentTime
            let file = storedPath directory owner
                old = nameOf (BackupFile (bearerCollection owner) (addUTCTime (-(31 * nominalDay)) time) Complete)
            change file withoutLinks
            writeFile (backups directory </> old) ""
            forM_ [-32, 1] $ \number -> do
                setModificationTime file (addUTCTime (number * nominalDay) time)
                backUpAll directory []
                    >>= (@?= failed ("Collection " <> name owner <> " seems to have been deleted in the future or before its last backup, so no old one was deleted. If the clock is right now, set the time of the deletion to the present by running this in the data directory: touch -h collections/" <> name owner <> ".sqlite"))
                readCreateProcess (proc "touch" ["-h", "collections" </> collectionFile owner]){cwd = Just directory} "" >>= (@?= "")
                backUpAll directory [] >>= (@?= silent)
                listDirectory (backups directory) >>= (@?= [old])
        , testCase "a backup waits for the end of a write, and leaves it out" . withBackups $ \directory -> do
            owner <- createOwner directory
            SQL.withConnection (storedPath directory owner) $ \connection -> do
                changing connection
                finished <- releasedLate (SQL.execute_ connection "ROLLBACK") (backUpAll directory [])
                finished @?= silent
            stored <- listDirectory (backups directory)
            mapM (fmap nub . titles . (backups directory </>)) stored >>= (@?= [["stored"]])
        , testCase "while a collection is locked for a backup, nobody reads an interrupted write" . withData $ \directory -> do
            owner <- createOwner directory
            let path = storedPath directory owner
            SQL.withConnection path $ \connection -> do
                changing connection
                forM_ ["", "-journal"] $ \suffix -> copyFile (path <> suffix) (directory </> "interrupted" <> suffix)
            forM_ ["", "-journal"] $ \suffix -> renameFile (directory </> "interrupted" <> suffix) (path <> suffix)
            ByteString.readFile path >>= assertBool "the write changed nothing yet" . ByteString.isInfixOf "changed"

            reader <- openFd path Posix.ReadOnly defaultFileFlags
            lockShared reader >>= (@?= Right ())
            backup <- releasedLate (closeFd reader) (backUp directory owner)
            ByteString.writeFile (directory </> "backup") backup
            titles (directory </> "backup") >>= (@?= ["stored"]) . nub
        , testCase "a directory that can’t hold the backups is an error" . withBackups $ \directory -> do
            owner <- createOwner directory
            setFileMode (backups directory) (ownerReadMode `unionFileModes` ownerExecuteMode)
            -- Root can write to it anyway, so only another user sees the message.
            user <- getEffectiveUserID
            backUpAll directory []
                >>= ( @?=
                        if user == 0
                            then silent
                            else failed ("There is no new backup of collection " <> name owner <> ". It could not be copied. The command needs write access to the directory for the backups, space for two copies there, and enough memory for another one.")
                    )
        , testCase "a missing directory for the backups, or a file in its place, is an error" . withData $ \directory ->
            forM_ ["missing", "authority.pem"] $ \place ->
                runIn directory ["backup-all", directory </> place] >>= (@?= failed "Nothing was backed up, because the directory for the backups or the one of the collections cannot be read.")
        , testCase "the number of days has to be positive" . withBackups $ \directory ->
            forM_ ["0", "-1", "030", "1.5", "", "many"] $ \number ->
                backUpAll directory ["--days", number] >>= (@?= failed "The number of days has to be a positive whole number, such as 30.")
        ]
  where
    backups directory = directory </> "backups"
    withBackups use = withData $ \directory -> createDirectory (backups directory) >> use directory
    backUpAll directory arguments = runIn directory ("backup-all" : arguments <> [backups directory])
    parsed files = [(name', file) | name' <- files, Just file <- [parseBackupFileName (osPath name')]]
    name = identifierOf :: Bearer -> ByteString
    nameOf = filePath . backupFileName

    -- With so little memory, SQLite writes changed pages to the file before the commit.
    changing connection =
        mapM_
            (SQL.execute_ connection)
            [ "WITH RECURSIVE numbered(n) AS (VALUES (1) UNION ALL SELECT n + 1 FROM numbered WHERE n < 200) INSERT INTO article (id, title, title_folded, url, state, created_at) SELECT randomblob(16), 'stored', 'stored', printf('https://example.com/%0*d', 300, n), 'unread', n FROM numbered"
            , "PRAGMA cache_size = 1"
            , "BEGIN IMMEDIATE"
            , "UPDATE article SET title = 'changed'"
            ]
