{- |
Module      : RestoreTests
Description : Tests of the command restore
-}
module RestoreTests (restoreTests) where

import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.List (sort)
import Executable
import RawHttp (Exchange (..), exchange, header, request)
import RunningServer
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (..), hFlush, openFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), StdStream (..), getProcessExitCode, withCreateProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

restoreTests :: TestTree
restoreTests =
    testGroup
        "Restoring a collection"
        [ testCase "a backup replaces its collection once the server has ended and only on request" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            let collection = identifierOf owner
                stored = ByteString.readFile (storedPath directory owner)
            backup <- serving directory port $ do
                add port owner "kept" >>= (@?= 303)
                backup <- backUp directory owner
                add port owner "newer" >>= (@?= 303)

                served <- stored
                restore directory ["--replace", identifierOf owner] backup
                    >>= (@?= inUse)
                stored >>= (@?= served)
                pure backup

            before <- stored
            restore directory [] backup
                >>= (@?= refused ("There is already a collection " <> collection <> ". To replace it and lose its changes since the backup, add --replace " <> collection <> "."))
            restore directory ["--replace", someCollection] backup >>= (@?= refused ("The backup contains another collection, " <> collection <> "."))
            stored >>= (@?= before)

            restore directory ["--replace", identifierOf owner] backup >>= (@?= Finished ExitSuccess ("Restored collection " <> collection <> ".\n") "")
            shown directory port owner >>= (@?= (200, [True, False]))
        , testCase "a backup creates its collection in another data directory, where its links work" . withData $ \directory -> withData $ \other -> do
            owner <- createOwner directory
            port <- freePort
            serving directory port (add port owner "kept") >>= (@?= 303)
            backup <- backUp directory owner

            finished <- restore other [] backup
            finishedStatus finished @?= ExitSuccess
            collectionFiles other >>= (@?= sort ["lock", collectionFile owner])
            shown other port owner >>= (@?= (200, [True, False]))
        , testCase "a one-time link that was opened after the backup is unopened again, and its new address stops working" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            let opening digit sent = post port (sent <> "/open") ("opening=" <> Char8.replicate 64 digit)
                statuses = mapM (\address -> exchangeStatus <$> exchange port (request "GET" address [] ""))
            (backup, sent, opened) <- serving directory port $ do
                created <- post port (ownerPage owner <> "/link") "scope=collection&days=7&permission=read&one-time=yes"
                let sent = newLink created
                backup <- backUp directory owner
                [opened] <- map (Char8.takeWhile (/= '?')) . header "Location" <$> opening 'a' sent
                statuses [sent, opened] >>= (@?= [404, 200])
                pure (backup, sent, opened)

            restore directory ["--replace", identifierOf owner] backup >>= (@?= ExitSuccess) . finishedStatus
            serving directory port $ do
                statuses [sent, opened] >>= (@?= [200, 404])
                list <- exchange port (request "GET" (ownerPage owner <> "/links") [] "")
                assertBool "the link isn’t listed as unopened" ("Nobody has opened the link yet." `ByteString.isInfixOf` exchangeBody list)
                opening 'b' sent >>= (@?= 303) . exchangeStatus
                statuses [sent, opened] >>= (@?= [404, 404])
        , testCase "a link with limited additions gets back those that it has used since the backup" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            let submitAll link = mapM (\number -> exchangeStatus <$> post port (link <> "/add") ("title=Title&url=https://example.com/" <> number)) ["1", "2"]
            (backup, link) <- serving directory port $ do
                link <- newLink <$> post port (ownerPage owner <> "/link") "scope=collection&days=7&permission=add&additions=1"
                backup <- backUp directory owner
                submitAll link >>= (@?= [303, 409])
                pure (backup, link)

            restore directory ["--replace", identifierOf owner] backup >>= (@?= ExitSuccess) . finishedStatus
            serving directory port $ submitAll link >>= (@?= [303, 409])
        , testCase "a restore that is killed while it reads changes nothing, and the next one succeeds" . withData $ \directory -> do
            owner <- createOwner directory
            backup <- backUp directory owner
            let stored = ByteString.readFile (storedPath directory owner)
                copy = directory </> "collections" </> "restore.tmp"
            change (storedPath directory owner) ["UPDATE capability SET petname = 'Owner'"]
            before <- stored

            command <- executable [dataDirectory directory, publicOrigin] ["restore", "--replace", identifierOf owner]
            within "the restore did not start in time" . withCreateProcess command $ \input _ _ process -> do
                forM_ input $ \pipe -> ByteString.hPut pipe (ByteString.dropEnd 1 backup) >> hFlush pipe
                awaitFile copy
                getProcessExitCode process >>= (@?= Nothing)
                kill process
            stored >>= (@?= before)

            restore directory ["--replace", identifierOf owner] backup >>= (@?= ExitSuccess) . finishedStatus
            stored >>= (@?= backup)
            collectionFiles directory >>= (@?= sort ["lock", collectionFile owner])
        , testCase "a restore succeeds even if its message can’t be printed" . forM_ brokenOutputs $ \(name, withOutput) -> withData $ \directory -> do
            owner <- createOwner directory
            backup <- backUp directory owner
            let stored = storedPath directory owner
            change stored ["UPDATE capability SET petname = 'Owner'"]
            finished <- withOutput $ \output -> restoreAs (\command -> command{std_out = UseHandle output}) directory ["--replace", identifierOf owner] backup
            (name, finished) @?= (name, silent)
            ByteString.readFile stored >>= (@?= backup)
        , testCase "an input that is no backup gives a message and creates nothing" . withData $ \directory -> withData $ \other -> do
            owner <- createOwner directory
            backup <- backUp directory owner
            let refuses message input = restore other [] input >>= (@?= refused message)
            refuses "The input is not a backup." ""
            refuses "The backup is incomplete or damaged." (ByteString.dropEnd 1 backup)
            forM_
                [ (newerSchema, "This version of Eselsohr does not support the schema version of the backup.")
                , (writeAheadLog, "The input differs from the backups of this version of Eselsohr.")
                , (missingIndex, "The input differs from the backups of this version of Eselsohr.")
                , (withoutLinks, "The backup contains no owner link, so nobody could open the collection.")
                , (strayTag, "The backup is damaged.")
                ]
                $ \(changes, message) -> do
                    let changed = directory </> "changed"
                    ByteString.writeFile changed backup
                    change changed changes
                    ByteString.readFile changed >>= refuses message
            collectionFiles other >>= (@?= ["lock"])
        , testCase "a terminal and a closed input are refused" . withData $ \directory -> do
            let from input = runAs (\command -> command{std_in = input}) [dataDirectory directory, publicOrigin] ["restore"]
            withTerminal (from . UseHandle) >>= (@?= failed "A backup is not text. Redirect it from a file or a pipe.")
            -- On macOS, the descriptor that takes the place of a closed input fails at once instead of looking unusual.
            closed <- from NoStream
            (finishedStatus closed, finishedOutput closed) @?= (ExitFailure 1, "")
            assertBool ("unexpected message: " <> show closed) $
                finishedErrors closed `elem` ["Standard input is closed, so nothing was done.\n", "Nothing was restored. The input could not be read to its end.\n"]
            collectionFiles directory >>= (@?= []) . filter (/= "lock")
        ]
  where
    refused message = failed ("Nothing was restored. " <> message)

    restore = restoreAs id
    restoreAs changed directory arguments backup = withSystemTempDirectory "eselsohr-backup" $ \other -> do
        ByteString.writeFile (other </> "backup") backup
        input <- openFile (other </> "backup") ReadMode
        runAs (\command -> changed command{std_in = UseHandle input}) [dataDirectory directory, publicOrigin] ("restore" : arguments)

    -- The path of the link that the response to a request for one shows.
    newLink = Char8.takeWhile (/= '"') . snd . ByteString.breakSubstring "/b/" . snd . ByteString.breakSubstring "https://example.org/b/" . exchangeBody

    shown directory port owner = do
        page <- serving directory port (visit port owner)
        pure (exchangeStatus page, [("https://example.com/" <> name) `ByteString.isInfixOf` exchangeBody page | name <- ["kept", "newer"]])
