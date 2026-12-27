{- |
Module      : BackupTests
Description : Tests of the command backup
-}
module BackupTests (backupTests) where

import Assertions (requireRight)
import Control.Concurrent (forkIO, killThread, newEmptyMVar, takeMVar, threadWaitRead, tryPutMVar)
import Control.Exception (bracket)
import Control.Monad (forM_, void)
import Data.ByteString qualified as ByteString
import Data.ByteString.Base64.URL qualified as Base64
import Data.ByteString.Char8 qualified as Char8
import Data.Char (toUpper)
import Data.List (nub, sort)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Database (withConnection)
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerHash, renderBearer)
import Executable
import RawHttp (Exchange (..))
import RunningServer
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (Handle)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.IO (FdOption (..), closeFd, fdToHandle, setFdOption)
import System.Posix.IO qualified as Posix
import System.Posix.Types (Fd (..))
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), getProcessExitCode, waitForProcess, withCreateProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

backupTests :: TestTree
backupTests =
    testGroup
        "Backing up a collection"
        [ testCase "a backup beside additions contains every article from before, and no bearer" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            serving directory port . forM_ ["a", "b", "c"] $ \round' -> do
                forM_ ["1", "2"] $ \number -> add port owner (round' <> number) >>= (@?= 303)
                before <- titles (storedPath directory owner)
                bytes <- beside [add port owner (round' <> "-" <> Char8.pack (show number)) | number <- [1 :: Int ..]] (backUp directory owner)

                withSystemTempDirectory "eselsohr-backup" $ \other -> do
                    ByteString.writeFile (other </> "backup") bytes
                    copied <- titles (other </> "backup")
                    (round', filter (`notElem` copied) before) @?= (round', [])
                secret <- requireRight (Base64.decodeUnpadded (encodedSecret owner))
                assertBool "no hash" (bearerHash owner `ByteString.isInfixOf` bytes)
                assertBool "a secret" (not (any (`ByteString.isInfixOf` bytes) [secret, encodedSecret owner]))
        , testCase "the server works while nobody reads a backup, whose command fails when its output is closed" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            serving directory port . waiting directory owner $ \output errors process -> do
                add port owner "new" >>= (@?= 303)
                statusesOf port [owner] >>= (@?= [200])
                identifier <- withConnection (storedPath directory owner) (`SQL.query_` "SELECT lower(hex(id)) FROM article WHERE title = 'new'")
                deleted <- case identifier of
                    [SQL.Only digits] -> post port (ownerPage owner <> "/delete") ("article=" <> encodeUtf8 (hyphenated digits))
                    _ -> assertFailure "the article is missing"
                exchangeStatus deleted @?= 303

                getProcessExitCode process >>= (@?= Nothing)
                closeFd output
                waitForProcess process >>= (@?= ExitFailure 1)
                ByteString.hGetContents errors >>= (@?= finishedErrors incomplete)
        , testCase "a killed backup leaves no file behind" . withData $ \directory -> do
            owner <- createOwner directory
            waiting directory owner $ \output _ process -> do
                getProcessExitCode process >>= (@?= Nothing)
                kill process
                collectionFiles directory >>= (@?= sort ["lock", collectionFile owner])
                closeFd output
        , testCase "an output that accepts nothing is an error" . withData $ \directory -> do
            owner <- createOwner directory
            forM_ brokenOutputs $ \(name, withOutput) -> do
                finished <- withOutput $ \output -> runInto output directory ["backup", identifierOf owner]
                (name, finished) @?= (name, incomplete)
        , testCase "a terminal is refused" . withData $ \directory -> do
            owner <- createOwner directory
            withTerminal $ \terminal -> do
                finished <- runInto terminal directory ["backup", identifierOf owner]
                finished @?= failed "A backup is not text. Redirect it to a file or a pipe."
        , testCase "a malformed identifier is refused before anything else" $
            forM_ ["", "../" <> someCollection, someCollection <> ".sqlite", map toUpper someCollection] $ \identifier -> do
                finished <- mapM (run []) [["backup", identifier], ["export", identifier], ["reset-owner", identifier], ["restore", "--replace", identifier]]
                (identifier, nub finished) @?= (identifier, pure $ failed "The collection has to be named by its identifier, which is the name of its file without .sqlite.")
        , testCase "a command that finds an empty file recommends a restore before the deletion" . withData $ \directory -> do
            owner <- createOwner directory
            writeFile (storedPath directory owner) ""
            forM_ [("backup", "No backup was written. "), ("export", "Nothing was exported. "), ("reset-owner", "The links were not changed. ")] $ \(command, outcome) ->
                runIn directory [command, identifierOf owner] >>= (@?= failed (outcome <> damagedFile))
        , testCase "a collection without a usable copy gives a message and no output" . withData $ \directory -> do
            let refuses identifier message = runIn directory ["backup", identifier] >>= (@?= failed ("No backup was written. " <> message))
            refuses someCollection "There is no collection with this identifier."
            forM_
                [ (newerSchema, "This version of Eselsohr does not support the schema version of the collection.")
                , (otherCollection, damagedFile)
                , (writeAheadLog, "Another program has changed the collection to use a write-ahead log, which Eselsohr does not support.")
                , (missingIndex, "The tables of the collection differ from those that this version of Eselsohr creates.")
                , (withoutLinks, "The collection has no owner link, because its owner deleted it.")
                , (strayTag, "The collection is damaged.")
                ]
                $ \(changes, message) -> do
                    owner <- createOwner directory
                    change (storedPath directory owner) changes
                    refuses (identifierOf owner) message
        ]
  where
    incomplete = failed "The backup could not be written completely. Delete what was written."
    encodedSecret = encodeUtf8 . Text.takeWhileEnd (/= '.') . renderBearer
    hyphenated digits = Text.intercalate "-" [Text.take count (Text.drop start digits) | (start, count) <- [(0, 8), (8, 4), (12, 4), (16, 4), (20, 12)]]

    -- Send requests in another thread for as long as the action takes, which starts after the first success.
    beside requests action = do
        succeeded <- newEmptyMVar
        bracket (forkIO (forM_ requests (\send -> send >>= void . tryPutMVar succeeded))) killThread $ \_ -> do
            takeMVar succeeded >>= (@?= 303)
            action

{- | Start a backup that is a little larger than a pipe, wait until its output arrives, and leave it there.
With 17 pages, the command waits when it closes its output, because its last part is smaller than the buffer of a handle.
-}
waiting :: FilePath -> Bearer -> (Fd -> Handle -> ProcessHandle -> IO a) -> IO a
waiting directory owner use = do
    -- This URL doesn’t fit into the page of its index.
    withConnection (storedPath directory owner) $ \connection ->
        SQL.execute_ connection "INSERT INTO article (id, title, title_folded, url, state, created_at) VALUES (x'123e4567e89b42d3a456426614174002', 'long', 'long', printf('https://example.com/%01500d', 0), 'unread', 0)"
    command <- executable [dataDirectory directory, publicOrigin] ["backup", identifierOf owner]
    (readEnd, writeEnd) <- Posix.createPipe
    -- The command would otherwise hold both ends of its output.
    setFdOption readEnd CloseOnExec True
    output <- fdToHandle writeEnd
    within "the backup did not end in time" . withCreateProcess command{std_out = UseHandle output} $ \_ _ errors process -> case errors of
        Just errors' -> threadWaitRead readEnd >> use readEnd errors' process
        Nothing -> assertFailure "the backup has no pipe"
