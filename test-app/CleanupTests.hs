{- |
Module      : CleanupTests
Description : Tests of the command cleanup
-}
module CleanupTests (cleanupTests) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, replicateM)
import Data.ByteString.Char8 qualified as Char8
import Data.List (sort)
import Data.Time (addUTCTime, getCurrentTime, nominalDay)
import Executable
import RawHttp (Exchange (..))
import RunningServer
import System.Directory (createDirectory, doesFileExist, removeDirectory, setModificationTime)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

cleanupTests :: TestTree
cleanupTests =
    testGroup
        "Removing the files of deleted collections"
        [ testCase "a deleted collection keeps its file until the server and the last backup are gone" . withData $ \directory -> do
            [deleted, other] <- replicateM 2 (createOwner directory)
            let backups = directory </> "backups"
                backup = backups </> identifierOf deleted <> ".2026-01-01T00-00-00Z.sqlite"
                file = storedPath directory deleted
                message start end = Finished ExitSuccess (start <> " the file of the deleted collection " <> identifierOf deleted <> end <> "\n") ""
                backUpAll = runIn directory ["backup-all", backups] >>= (@?= silent)
            createDirectory backups
            writeFile backup ""

            port <- freePort
            serving directory port $ do
                post port (ownerPage deleted <> "/delete-collection") "confirm=yes" >>= (@?= 303) . exchangeStatus
                cleanUp directory [] >>= (@?= inUse)
                statusesOf port [deleted, other] >>= (@?= [404, 200])

            -- The backup is older than the deletion, which was 31 days ago.
            getCurrentTime >>= setModificationTime file . addUTCTime (-(31 * nominalDay))
            cleanUp directory ["--backups", backups] >>= (@?= message "Kept" ", because there are still backups of it. Run the command again once backup-all has deleted them.")
            backUpAll
            doesFileExist backup >>= (@?= False)
            cleanUp directory ["--backups", backups] >>= (@?= message "Removed" ".")
            collectionFiles directory >>= (@?= sort ["lock", collectionFile other])

            -- Two backups of the other collection can’t begin in the same second.
            threadDelay 1000000
            backUpAll
            cleanUp directory [] >>= (@?= Finished ExitSuccess "There are no files of deleted collections.\n" "")
            serving directory port (statusesOf port [deleted, other]) >>= (@?= [404, 200])
        , testCase "a problem is an error that names the collection, and the files of the others are removed" . withData $ \directory -> do
            owners@[empty, newer, stuck, _] <- replicateM 4 (createOwner directory)
            let path = storedPath directory
            forM_ owners $ \owner -> change (path owner) withoutLinks
            writeFile (path empty) ""
            change (path newer) newerSchema
            createDirectory (path stuck <> "-shm")

            finished <- cleanUp directory []
            (finishedStatus finished, length (Char8.lines (finishedOutput finished))) @?= (ExitFailure 1, 1)
            sort (Char8.lines (finishedErrors finished))
                @?= sort
                    [ "There is a problem with collection " <> identifierOf empty <> ". Its file is not a database. Restore a backup of this collection. If there is none and the file is empty, which an interrupted create-collection can cause, you can delete it."
                    , "There is a problem with collection " <> identifierOf newer <> ". This version of Eselsohr does not support the schema version of the collection."
                    , notRemoved stuck
                    ]
            files <- collectionFiles directory
            files @?= sort (["lock", collectionFile stuck <> "-shm"] <> map collectionFile [empty, newer, stuck])
        , testCase "a missing directory of backups removes nothing" . withData $ \directory -> do
            owner <- createOwner directory
            change (storedPath directory owner) withoutLinks
            cleanUp directory ["--backups", directory </> "missing"]
                >>= (@?= failed "Nothing was removed, because the directory with the backups cannot be read.")
            collectionFiles directory >>= (@?= sort ["lock", collectionFile owner])
        , testCase "files are removed and a problem is reported even if standard output can’t be written" . forM_ brokenOutputs $ \(name, withOutput) -> withData $ \directory -> do
            [deleted, stuck] <- replicateM 2 (createOwner directory)
            let path = storedPath directory
                cleansUp finished files = do
                    withOutput (\output -> runInto output directory ["cleanup"]) >>= (@?= (name, finished)) . (name,)
                    collectionFiles directory >>= (@?= sort ("lock" : files))
            forM_ [deleted, stuck] $ \owner -> change (path owner) withoutLinks
            createDirectory (path stuck <> "-shm")
            cleansUp (failed (notRemoved stuck)) [collectionFile stuck, collectionFile stuck <> "-shm"]
            removeDirectory (path stuck <> "-shm")
            cleansUp silent []
        ]
  where
    cleanUp directory arguments = runIn directory ("cleanup" : arguments)
    notRemoved owner = "The file of the deleted collection " <> identifierOf owner <> " could not be removed."
