{- |
Module      : LockTests
Description : Tests of the lock of the collections directory within one process

The tests cover the lock file itself, what else can stand in its place, that nothing releases a lock early, and which locks exclude each other within this process, where GHC takes part in the decision.
How the lock works between processes is tested with the executable, in @ExecutableTests@ of the web suite.
-}
module LockTests (lockTests) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, unless, void)
import Data.Bits ((.&.))
import Eselsohr.Store.SQLite.Lock
import Eselsohr.Store.SQLite.Open (CollectionDirectory, directoryPath, mkCollectionDirectory)
import SqliteFixtures (requireRight)
import System.Directory (createDirectory, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Info (os)
import System.Mem (performMajorGC)
import System.Posix.Files (createSymbolicLink, fileMode, fileSize, getSymbolicLinkStatus, ownerWriteMode, setFileMode, setOwnerAndGroup)
import System.Posix.User (getEffectiveUserID)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))

lockTests :: TestTree
lockTests =
    testGroup
        "Lock of the collections directory"
        [ testCase "the lock file is created for its owner only, and stays" . withDirectory $ \directory -> do
            holdSharedLock directory >>= (@?= Right ())
            listDirectory (directoryPath directory) >>= (@?= ["lock"])
            status <- getSymbolicLinkStatus (lockFile directory)
            fileMode status .&. 0o777 @?= 0o600
        , testCase "an existing lock file keeps its contents" . forM_ [holdSharedLock, exclusive] $ \hold -> withDirectory $ \directory -> do
            writeFile (lockFile directory) "kept"
            hold directory >>= (@?= Right ())
            getSymbolicLinkStatus (lockFile directory) >>= (@?= 4) . fileSize
        , testCase "something else in the place of the lock file is an error and stays" . forM_ obstacles $ \(name, obstruct) -> withDirectory $ \directory -> do
            obstruct (directoryPath directory)
            before <- listDirectory (directoryPath directory)

            shared <- holdSharedLock directory
            alone <- exclusive directory
            (name, shared, alone) @?= (name, Left LockUnavailable, Left LockUnavailable)
            listDirectory (directoryPath directory) >>= (@?= before)
        , testCase "a lock file that can’t be read is an error" . withDirectory $ \directory -> do
            writeFile (lockFile directory) ""
            setFileMode (lockFile directory) ownerWriteMode
            -- Root can read it anyway.
            user <- getEffectiveUserID
            unless (user == 0) $ do
                holdSharedLock directory >>= (@?= Left LockUnavailable)
                exclusive directory >>= (@?= Left LockUnavailable)
        , testCase "a directory of another user is refused, and nothing is created there" . withDirectory $ \directory -> do
            user <- getEffectiveUserID
            foreignDirectory <-
                if user == 0
                    then directory <$ setOwnerAndGroup (directoryPath directory) 1 1
                    else mkCollectionDirectory (if os == "linux" then "/proc" else "/") >>= requireRight
            holdSharedLock foreignDirectory >>= (@?= Left ForeignDirectory)
            exclusive foreignDirectory >>= (@?= Left ForeignDirectory)
            listDirectory (directoryPath directory) >>= (@?= [])
        , testCase "shared locks go together and exclude an exclusive one, also after a garbage collection" . withDirectory $ \directory -> do
            holdSharedLock directory >>= (@?= Right ())
            holdSharedLock directory >>= (@?= Right ())
            collectGarbage
            exclusive directory >>= (@?= Left LockHeld)
        , testCase "an exclusive lock excludes all others, also after a garbage collection" . withDirectory $ \directory -> do
            lock <- requireRight =<< holdExclusiveLock directory
            directoryPath (lockedDirectory lock) @?= directoryPath directory
            collectGarbage
            holdSharedLock directory >>= (@?= Left LockHeld)
            exclusive directory >>= (@?= Left LockHeld)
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
lockFile directory = directoryPath directory </> "lock"

exclusive :: CollectionDirectory -> IO (Either LockError ())
exclusive = fmap void . holdExclusiveLock

withDirectory :: (CollectionDirectory -> Assertion) -> Assertion
withDirectory use = withSystemTempDirectory "eselsohr-lock" $ \path -> mkCollectionDirectory path >>= requireRight >>= use
