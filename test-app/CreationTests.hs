{- |
Module      : CreationTests
Description : Tests of creating a collection
-}
module CreationTests (creationTests) where

import Control.Monad (forM_, replicateM)
import Data.List (delete, nub, sort)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Eselsohr.Store.SQLite.Bearer (renderBearer)
import Executable
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Info (os)
import System.Process (CmdSpec (..), CreateProcess (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

creationTests :: TestTree
creationTests =
    testGroup
        "Creating collections"
        [ testCase "each collection has its own file and owner URL" . withData $ \directory -> do
            owners <- replicateM 3 (createOwner directory)

            files <- collectionFiles directory
            files @?= sort ("lock" : map collectionFile owners)
            length (nub files) @?= 4
            length (nub (map secret owners)) @?= 3
        , testCase "the locale doesn’t change the paths, which can have any bytes" . withData $ \directory ->
            -- The executable gets no variable for the locale, so its encoding would be ASCII.
            -- GHC writes the second name as the byte FF, which isn’t UTF-8 and which macOS doesn’t accept.
            forM_ ("f\252r sp\228ter" : ["\xDCFF" | os /= "darwin"]) $ \name -> do
                let other = directory </> name
                    backups = other </> "backups"
                forM_ [other </> "collections", backups] (createDirectoryIfMissing True)
                owner <- createOwner other
                runAs withBackups [dataDirectory other, publicOrigin] ["backup-all"] >>= (@?= silent)
                runAs withBackups [dataDirectory other, publicOrigin] ["cleanup", "--backups"] >>= (@?= Finished ExitSuccess "There are no files of deleted collections.\n" "")
                collectionFiles other >>= (@?= sort ["lock", collectionFile owner])
                listDirectory backups >>= (@?= 1) . length
        , testCase "a failed creation is an error and leaves no file" . withData $ \directory -> do
            -- SQLite opens no file with a path this long, although the file system does.
            let long = foldl (</>) directory (replicate 3 (replicate 200 'x'))
            createDirectoryIfMissing True (long </> "collections")

            runIn long ["create-collection"] >>= (@?= failed "The collections directory cannot hold a new collection file.")
            collectionFiles long >>= (@?= ["lock"])
        , testCase "an owner URL that cannot be printed is an error and keeps the collection" . forM_ brokenOutputs $ \(name, withOutput) -> withData $ \directory -> do
            finished <- withOutput $ \output -> runInto output directory ["create-collection"]

            files <- collectionFiles directory
            case delete "lock" files of
                [file] | Just identifier <- Text.stripSuffix ".sqlite" (Text.pack file) -> do
                    let message = "The owner link could not be printed. Reset the owner of collection " <> identifier <> " to get another link."
                    (name, finished) @?= (name, failed (encodeUtf8 message))
                _ -> assertFailure (name <> " left " <> show files)
        ]
  where
    -- The shell adds the last argument, because @process@ leaves out the bytes of an argument that aren’t UTF-8.
    withBackups command = case cmdspec command of
        RawCommand path arguments -> command{cmdspec = RawCommand "/bin/sh" (["-c", "exec \"$0\" \"$@\" \"$ESELSOHR_DATA_DIR/backups\"", path] <> arguments)}
        ShellCommand _ -> command
    secret = Text.takeWhileEnd (/= '.') . renderBearer
