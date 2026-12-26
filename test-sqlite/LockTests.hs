{- |
Module      : LockTests
Description : Tests of the lock of the collections directory within one process

The tests cover locks within one process, where GHC also takes part in the decision.
Those between processes are tested in @ExecutableTests@ of the web suite.
-}
module LockTests (lockTests) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, unless, void)
import Data.Bits ((.&.))
import Eselsohr.Store.SQLite.Lock
import Eselsohr.Store.SQLite.Open (CollectionDirectory, mkCollectionDirectory)
import SqliteFixtures (directoryOf, osPath, requireRight, withDirectory)
import System.Directory (createDirectory, listDirectory, removeDirectoryRecursive, renameDirectory, renameFile)
import System.FilePath ((</>))
import System.Info (os)
import System.Mem (performMajorGC)
import System.Posix.Files (createSymbolicLink, fileMode, fileSize, getSymbolicLinkStatus, ownerWriteMode, setFileMode, setOwnerAndGroup)
import System.Posix.User (getEffectiveUserID)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

lockTests :: TestTree
lockTests =
    testGroup
        "Lock of the collections directory"
        [ testCase "the lock file is created for its owner only, and stays" . withDirectory $ \_ directory -> do
            shared directory >>= (@?= Right ())
            listDirectory (directoryOf directory) >>= (@?= ["lock"])
            status <- getSymbolicLinkStatus (lockFile directory)
            fileMode status .&. 0o777 @?= 0o600
        , testCase "an existing lock file keeps its contents" . forM_ [shared, exclusive] $ \hold -> withDirectory $ \_ directory -> do
            writeFile (lockFile directory) "kept"
            hold directory >>= (@?= Right ())
            getSymbolicLinkStatus (lockFile directory) >>= (@?= 4) . fileSize
        , testCase "something else in the place of the lock file is an error and stays" . forM_ obstacles $ \(name, obstruct) -> withDirectory $ \_ directory -> do
            obstruct (directoryOf directory)
            before <- listDirectory (directoryOf directory)

            together <- shared directory
            alone <- exclusive directory
            (name, together, alone) @?= (name, Left LockUnavailable, Left LockUnavailable)
            listDirectory (directoryOf directory) >>= (@?= before)
        , testCase "a lock file that can’t be read is an error" . withDirectory $ \_ directory -> do
            writeFile (lockFile directory) ""
            setFileMode (lockFile directory) ownerWriteMode
            -- Root can read it anyway.
            user <- getEffectiveUserID
            unless (user == 0) $ do
                shared directory >>= (@?= Left LockUnavailable)
                exclusive directory >>= (@?= Left LockUnavailable)
        , testCase "a directory of another user is refused, and nothing is created there" . withDirectory $ \_ directory -> do
            user <- getEffectiveUserID
            foreignDirectory <-
                if user == 0
                    then directory <$ setOwnerAndGroup (directoryOf directory) 1 1
                    else mkCollectionDirectory (osPath (if os == "linux" then "/proc" else "/")) >>= requireRight
            shared foreignDirectory >>= (@?= Left ForeignDirectory)
            exclusive foreignDirectory >>= (@?= Left ForeignDirectory)
            listDirectory (directoryOf directory) >>= (@?= [])
        , testCase "shared locks go together and exclude an exclusive one, also after a garbage collection" . withDirectory $ \_ directory -> do
            shared directory >>= (@?= Right ())
            shared directory >>= (@?= Right ())
            collectGarbage
            exclusive directory >>= (@?= Left LockHeld)
        , testCase "an exclusive lock excludes all others, also after a garbage collection" . withDirectory $ \_ directory -> do
            lock <- requireRight =<< holdExclusiveLock directory
            directoryOf (lockedDirectory lock) @?= directoryOf directory
            collectGarbage
            shared directory >>= (@?= Left LockHeld)
            exclusive directory >>= (@?= Left LockHeld)
        , testCase "a shared lock tells whether the directory is in its place" . withDirectory $ \_ parent -> do
            let path = directoryOf parent </> "collections"
                elsewhere = directoryOf parent </> "elsewhere"
            createDirectory path
            directory <- requireRight =<< mkCollectionDirectory (osPath path)
            inPlace <- requireRight =<< holdSharedLock directory
            inPlace >>= (@?= True)

            renameDirectory path elsewhere
            inPlace >>= (@?= False)
            createDirectory path
            inPlace >>= (@?= False)
            shared directory >>= (@?= Right ())
            inPlace >>= (@?= False)
            removeDirectoryRecursive path
            renameDirectory elsewhere path
            inPlace >>= (@?= True)

            renameFile (path </> "lock") (path </> "moved")
            createSymbolicLink (path </> "moved") (path </> "lock")
            inPlace >>= (@?= False)
        , testCase "the lock file of a removed directory is not taken for another one" . withDirectory $ \_ parent -> do
            -- A file system can give the number of a removed file to the next one, but not while the file is open.
            let path = directoryOf parent </> "collections"
            createDirectory path
            directory <- requireRight =<< mkCollectionDirectory (osPath path)
            inPlace <- requireRight =<< holdSharedLock directory
            collectGarbage

            forM_ [1 :: Int .. 20] $ \_ -> do
                removeDirectoryRecursive path
                createDirectory path
                writeFile (lockFile directory) ""
                inPlace >>= (@?= False)
        ]
  where
    obstacles :: [(String, FilePath -> IO ())]
    obstacles =
        [ ("a link", \directory -> writeFile (directory </> "target") "" >> createSymbolicLink (directory </> "target") (directory </> "lock"))
        , ("a link without a target", \directory -> createSymbolicLink (directory </> "target") (directory </> "lock"))
        , ("a directory", \directory -> createDirectory (directory </> "lock"))
        ]

-- | Collect garbage and give the finalizers time to close the handles that nothing refers to.
collectGarbage :: IO ()
collectGarbage = performMajorGC >> threadDelay 20000

lockFile :: CollectionDirectory -> FilePath
lockFile directory = directoryOf directory </> "lock"

shared, exclusive :: CollectionDirectory -> IO (Either LockError ())
shared = fmap void . holdSharedLock
exclusive = fmap void . holdExclusiveLock
