{- |
Module      : Main
Description : Entry point of the SQLite adapter test suite
-}
module Main (main) where

import AddTests (addTests, deletionTests, limitTests, previewTests, quotaTests)
import BackupDirectoryTests (backupDirectoryTests)
import BackupTests (backupTests)
import BearerTests (bearerTests)
import CheckTests (checkTests)
import CleanupTests (cleanupTests)
import CodecTests (codecTests)
import CollectionDeletionTests (collectionDeletionTests)
import CreateTests (createTests)
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple (Only (..))
import Database.SQLite.Simple qualified as SQL
import DescendantTests (descendantTests)
import ExportTests (exportTests)
import FetchedAdditionTests (fetchedAdditionTests)
import LinkTests (linkTests)
import ListingTests (listingTests)
import LockTests (lockTests)
import OneTimeLinkTests (oneTimeLinkTests)
import OpenTests (lifetimeTests, metadataTests, openingTests)
import ReadTests (readTests)
import ResetTests (resetTests)
import RestoreTests (restoreTests)
import RuntimeTests (runtimeTests)
import SchemaTests (schemaTests)
import SqliteFixtures (withDatabase)
import Suite (suiteMain)
import Test.Tasty (localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit ((@?=))
import TitleTests (stateTests, titleTests)
import TransactionTests (transactionTests)
import TurnTests (turnTests)

main :: IO ()
main = do
    withDatabase $ \connection -> do
        version <- SQL.query_ connection "SELECT sqlite_version(), sqlite_source_id()" :: IO [(Text, Text)]
        options <- SQL.query_ connection "PRAGMA compile_options" :: IO [Only Text]

        putStrLn ("SQLite version and source: " <> show version)
        putStrLn ("SQLite compile options: " <> show options)
        map fst version @?= ["3.45.0"]
        -- A build that ignores the flags of cabal.project contains full-text search and other unused parts.
        [option | Only option <- options, any (`Text.isPrefixOf` option) ["ENABLE_", "USE_URI"]] @?= []

    suiteMain . localOption (mkTimeout 5000000) $ testGroup "SQLite" [openingTests, metadataTests, lifetimeTests, lockTests, schemaTests, codecTests, bearerTests, createTests, readTests, listingTests, addTests, quotaTests, limitTests, previewTests, titleTests, stateTests, transactionTests, deletionTests, linkTests, oneTimeLinkTests, descendantTests, collectionDeletionTests, checkTests, backupTests, backupDirectoryTests, restoreTests, cleanupTests, exportTests, resetTests, turnTests, runtimeTests, fetchedAdditionTests]
