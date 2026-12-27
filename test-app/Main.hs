{- |
Module      : Main
Description : Entry point of the tests that start the built executable

Only the executable chooses the clock, the random generator, the streams, the exit status, and the check of the directories, and passes the quota on, so these tests run it as an operator does.

The suite runs one test at a time, because a new process would hold the open pipes of another test.
-}
module Main (main) where

import BackupTests (backupTests)
import CleanupTests (cleanupTests)
import CommandTests (commandTests)
import CreationTests (creationTests)
import ExportTests (exportTests)
import LockTests (lockTests)
import ResetTests (resetTests)
import RestoreTests (restoreTests)
import ServeTests (serveTests)
import StopTests (stopTests)
import StoredBackupTests (storedBackupTests)
import Suite (suiteMain)
import Test.Tasty (localOption, testGroup)
import Test.Tasty.Runners (NumThreads (..))

main :: IO ()
main = suiteMain . localOption (NumThreads 1) $ testGroup "Executable" [commandTests, creationTests, serveTests, stopTests, backupTests, storedBackupTests, exportTests, resetTests, restoreTests, cleanupTests, lockTests]
