{- |
Module      : LockTests
Description : Tests of the lock that the server and the commands share

In these tests, this process takes the exclusive lock, because no command holds it for long.
-}
module LockTests (lockTests) where

import Control.Exception (bracket)
import Control.Monad (forM, forM_, void, (>=>))
import Data.ByteString qualified as ByteString
import Eselsohr.Store.SQLite.Lock (LockError (..), holdExclusiveLock)
import Eselsohr.Store.SQLite.Open (mkCollectionDirectory)
import Executable
import Network.Socket (close)
import Network.Wai.Handler.Warp (openFreePort)
import Paths (osPath)
import RunningServer
import System.Directory (createDirectory)
import System.FilePath ((</>))
import System.Posix.Files (createNamedPipe, createSymbolicLink, ownerModes)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

lockTests :: TestTree
lockTests =
    testGroup
        "Locking the collections directory"
        [ testCase "a command that holds the lock alone stops all others" . withData $ \directory -> do
            _ <- createOwner directory
            before <- stored directory
            holdAlone directory >>= (@?= Right ())

            -- The server would report the occupied address if it tried to listen.
            bracket openFreePort (close . snd) $ \(port, _) -> forM_ collectionCommands $ \command -> do
                finished <- run [dataDirectory directory, publicOrigin, listenAddress (loopbackAddress (fromIntegral port))] command
                finished @?= (if command `elem` [["restore"], ["cleanup"]] then inUse else replacing)
            stored directory >>= (@?= before)
        , testCase "a server lets other commands share the lock until it is killed" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            servingOn directory (serverOn (loopbackAddress port)){serverEnd = kill} $ do
                second <- createOwner directory
                another <- freePort
                serving directory another $ do
                    statusesOf port [second] >>= (@?= [200])
                    statusesOf another [owner] >>= (@?= [200])
                -- The other commands have ended, so only the first server still holds the lock.
                holdAlone directory >>= (@?= Left LockHeld)
            holdAlone directory >>= (@?= Right ())
        , testCase "two data directories with the same collections share the lock" . withData $ \directory -> do
            let other = directory </> "other"
            createDirectory other
            createSymbolicLink (directory </> "collections") (other </> "collections")
            holdAlone directory >>= (@?= Right ())
            runIn other ["create-collection"] >>= (@?= replacing)
            collectionFiles directory >>= (@?= ["lock"])
        , testCase "a named pipe in the place of the lock file stops every command" . withData $ \directory -> do
            -- If a command waited for a writer, only its parent could end it, which is why this is no test of the function.
            createNamedPipe (directory </> "collections" </> "lock") ownerModes
            forM_ collectionCommands $
                runIn directory >=> (@?= failed "The file collections/lock in the data directory cannot be opened or locked.")
            collectionFiles directory >>= (@?= ["lock"])
        ]
  where
    -- While this process holds the lock, it can’t read the lock file.
    stored directory = do
        files <- filter (/= "lock") <$> collectionFiles directory
        forM files $ \file -> (file,) <$> ByteString.readFile (directory </> "collections" </> file)

-- | Hold the lock alone in this process, which never releases it.
holdAlone :: FilePath -> IO (Either LockError ())
holdAlone directory = do
    collections <- mkCollectionDirectory (osPath (directory </> "collections")) >>= either (assertFailure . show) pure
    void <$> holdExclusiveLock collections
