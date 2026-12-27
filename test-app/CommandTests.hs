{- |
Module      : CommandTests
Description : Tests of the arguments, the configuration, and the streams of the commands
-}
module CommandTests (commandTests) where

import Control.Monad (forM_, (>=>))
import Data.ByteString qualified as ByteString
import Data.List (sort)
import Executable
import System.Directory (createDirectory, doesDirectoryExist, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Info (os)
import System.Process (CreateProcess (..), StdStream (..), callProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

commandTests :: TestTree
commandTests =
    testGroup "Commands and configuration" $
        [ testCase "--version prints the name and the version" $ do
            run [] ["--version"] >>= (@?= Finished ExitSuccess "eselsohr 2.0.0\n" "")
        , testCase "other arguments print the usage" $ do
            let usage = "Usage: eselsohr serve | eselsohr create-collection | eselsohr backup COLLECTION | eselsohr backup-all [--days DAYS] DIRECTORY | eselsohr export COLLECTION | eselsohr reset-owner COLLECTION | eselsohr restore [--replace COLLECTION] | eselsohr cleanup [--backups DIRECTORY] | eselsohr --version"
            forM_ otherArguments $ \arguments -> run [] arguments >>= (@?= (arguments, failed usage)) . (arguments,)
        , testCase "an unusable configuration starts nothing and creates nothing" . withSystemTempDirectory "eselsohr-executable" $ \directory -> do
            let empty = directory </> "empty"
                occupied = directory </> "occupied"
                usable = directory </> "usable"
                file = directory </> "file"
            mapM_ createDirectory [empty, occupied, usable, usable </> "collections"]
            writeFile file "kept"
            writeFile (occupied </> "collections") "kept"
            before <- contents directory

            let missing = "ESELSOHR_DATA_DIR must name an existing directory."
                incomplete = "ESELSOHR_DATA_DIR must contain an existing collections directory."
                unknown = "ESELSOHR_COLECTION_QUOTA is not a variable of Eselsohr. It reads only these: ESELSOHR_DATA_DIR, ESELSOHR_LISTEN, ESELSOHR_PUBLIC_ORIGIN, ESELSOHR_COLLECTION_QUOTA."
                rows =
                    [ ([], "ESELSOHR_DATA_DIR is not set.")
                    , ([dataDirectory usable, publicOrigin, ("ESELSOHR_COLECTION_QUOTA", "20000")], unknown)
                    , ([dataDirectory (directory </> "absent"), publicOrigin], missing)
                    , ([dataDirectory file, publicOrigin], missing)
                    , ([dataDirectory empty, publicOrigin], incomplete)
                    , ([dataDirectory occupied, publicOrigin], incomplete)
                    , ([dataDirectory usable], "ESELSOHR_PUBLIC_ORIGIN is not set.")
                    , ([dataDirectory usable, ("ESELSOHR_PUBLIC_ORIGIN", "https://example.org/")], "ESELSOHR_PUBLIC_ORIGIN must be a lowercase origin such as https://example.org, without a trailing slash, path, query, fragment, or user information.")
                    , ([dataDirectory usable, ("ESELSOHR_PUBLIC_ORIGIN", "https://ab--cd.example")], "ESELSOHR_PUBLIC_ORIGIN must have a host that IDNA 2008 allows, so its name contains neither emoji, for example, nor a part such as ab--cd.")
                    , ([dataDirectory usable, publicOrigin, ("ESELSOHR_LISTEN", "127.0.0.1")], "ESELSOHR_LISTEN must be host:port, such as 127.0.0.1:6979 or [::1]:6979, the absolute path of a Unix socket with at most 103 visible ASCII characters, or systemd for a socket that systemd passes.")
                    , ([dataDirectory usable, publicOrigin, ("ESELSOHR_COLLECTION_QUOTA", "0")], "ESELSOHR_COLLECTION_QUOTA must be a positive whole number of articles such as 5000, without a sign, leading zeros, or separators.")
                    ]
            forM_ rows $ \(environment, message) -> forM_ collectionCommands $ run environment >=> (@?= failed message)
            contents directory >>= (@?= before)
        , testCase "variables without the prefix have no influence" . withData $ \directory -> do
            let others = [("ESELSOHR", "1"), ("OTHER_ESELSOHR_LISTEN", "1"), ("eselsohr_listen", "1")]
            finished <- run (dataDirectory directory : publicOrigin : others) ["create-collection"]
            (finishedStatus finished, finishedErrors finished) @?= (ExitSuccess, "")
        , testCase "a closed output stream stops every command" . withData $ \directory -> do
            let withoutInput process = process{std_in = NoStream}
                withoutOutput process = process{std_out = NoStream}
                withoutErrors process = process{std_err = NoStream}
            forM_ (["--version"] : [] : collectionCommands) $ \command -> do
                let without streams = runAs streams [dataDirectory directory, publicOrigin] command
                without withoutOutput >>= (@?= failed "Standard output is not open for writing, so nothing was done.")
                forM_ [withoutErrors, withoutOutput . withoutErrors, withoutInput . withoutOutput . withoutErrors] $
                    without >=> (@?= Finished (ExitFailure 1) "" "")
            collectionFiles directory >>= (@?= [])
        ]
            <> [oldLibraryTest | os == "linux"]
  where
    otherArguments =
        [[], ["--help"], ["--version", "extra"], ["serve", "extra"], ["create-collection", "extra"]]
            <> [["backup"], ["backup", someCollection, "extra"], ["export"], ["export", someCollection, "extra"], ["reset-owner"], ["reset-owner", someCollection, "extra"]]
            <> [["backup-all"], ["backup-all", "--days"], ["backup-all", "--days", "30"], ["backup-all", "directory", "extra"], ["backup-all", "--days", "30", "directory", "extra"]]
            <> [["restore", someCollection], ["restore", "--replace"], ["restore", "--replace", someCollection, "extra"]]
            <> [["cleanup", "directory"], ["cleanup", "--backups"], ["cleanup", "--backups", "directory", "extra"]]
    contents path = do
        isDirectory <- doesDirectoryExist path
        if isDirectory
            then listDirectory path >>= fmap (((path, Nothing) :) . concat) . mapM (contents . (path </>)) . sort
            else (\content -> [(path, Just content)]) <$> ByteString.readFile path

-- | macOS doesn’t let another library replace a single function in this way.
oldLibraryTest :: TestTree
oldLibraryTest = testCase "an old library of SQLite stops every command" . withData $ \directory -> do
    let library = directory </> "old.so"
    writeFile (directory </> "old.c") "int sqlite3_libversion_number(void) { return 3043002; }"
    callProcess "cc" ["-shared", "-fPIC", "-o", library, directory </> "old.c"]
    forM_ collectionCommands $
        run [dataDirectory directory, publicOrigin, ("LD_PRELOAD", library)]
            >=> (@?= failed "The SQLite library of the system is too old. Eselsohr needs version 3.44 or later.")
    collectionFiles directory >>= (@?= [])
