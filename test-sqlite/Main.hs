{- |
Module      : Main
Description : Entry point of the SQLite adapter test suite
-}
module Main (main) where

import AdditionTests (additionTests)
import ArticleDeletionTests (articleDeletionTests)
import AuthorityTests (authorityTests)
import BackupDirectoryTests (backupDirectoryTests)
import BackupTests (backupTests)
import BearerTests (bearerTests)
import BindingTests (bindingTests)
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
import EditTests (editTests)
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

    -- Shorter than 'commandWait', so a command fails its test if it ignores the shorter wait that the test gives it.
    suiteMain . localOption (mkTimeout 9000000) $
        testGroup
            "SQLite"
            [ -- The library that reads the file
              bindingTests
            , -- The file and its values
              openingTests
            , metadataTests
            , lifetimeTests
            , lockTests
            , schemaTests
            , codecTests
            , bearerTests
            , -- Operations with a link
              authorityTests
            , transactionTests
            , readTests
            , listingTests
            , additionTests
            , editTests
            , articleDeletionTests
            , linkTests
            , oneTimeLinkTests
            , descendantTests
            , collectionDeletionTests
            , -- What a command does with a collection
              createTests
            , checkTests
            , backupTests
            , backupDirectoryTests
            , restoreTests
            , cleanupTests
            , exportTests
            , resetTests
            , -- What the server does with many collections
              turnTests
            , runtimeTests
            , fetchedAdditionTests
            ]
