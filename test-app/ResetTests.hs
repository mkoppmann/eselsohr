{- |
Module      : ResetTests
Description : Tests of the command reset-owner
-}
module ResetTests (resetTests) where

import Assertions (requireJust)
import Control.Monad (forM_, void)
import Data.ByteString qualified as ByteString
import Data.List (nub)
import Database (withConnection)
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, bearerHash, newBearer, renderBearer)
import Executable
import RawHttp (Exchange (..))
import RunningServer
import System.Directory (removeFile)
import System.Exit (ExitCode (..))
import System.Process (waitForProcess, withCreateProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

resetTests :: TestTree
resetTests =
    testGroup
        "Resetting the owner"
        [ testCase "a running server accepts only the new link afterward, which shows the articles" . withData $ \directory -> do
            owner <- createOwner directory
            neighbor <- createOwner directory
            child <- requireJust (newBearer (bearerCollection owner) (ByteString.replicate 32 1))
            withConnection (storedPath directory owner) $ \connection -> do
                SQL.execute connection "INSERT INTO capability SELECT x'123e4567e89b42d3a456426614174001', ?, id, NULL, 4000000000000000, 1, 'Shared', NULL, NULL FROM capability WHERE parent_id IS NULL" (SQL.Only (bearerHash child))
                SQL.execute_ connection "INSERT INTO capability_permission VALUES (x'123e4567e89b42d3a456426614174001', 'read')"

            port <- freePort
            renewed <- serving directory port $ do
                add port owner "kept" >>= (@?= 303)
                statusesOf port [owner, child, neighbor] >>= (@?= [200, 200, 200])
                renewed <- resetOwner directory owner
                statusesOf port [owner, child, neighbor] >>= (@?= [404, 404, 200])
                page <- visit port renewed
                (exchangeStatus page, "https://example.com/kept" `ByteString.isInfixOf` exchangeBody page) @?= (200, True)
                pure renewed
            again <- resetOwner directory owner
            length (nub (map renderBearer [owner, renewed, again])) @?= 3
        , testCase "a reset waits longer than a request for a blocked collection" . withData $ \directory -> do
            owner <- createOwner directory
            withConnection (storedPath directory owner) $ \connection -> do
                SQL.execute_ connection "BEGIN IMMEDIATE"
                void $ releasedLate (SQL.execute_ connection "ROLLBACK") (resetOwner directory owner)
        , testCase "an output that accepts nothing is an error, after which the previous links have ended" . withData $ \directory ->
            forM_ brokenOutputs $ \(name, withOutput) -> do
                owner <- createOwner directory
                port <- freePort
                finished <- withOutput $ \output -> runInto output directory ["reset-owner", identifierOf owner]
                (name, finished) @?= (name, failed ("The new owner link could not be printed, and all previous links to collection " <> identifierOf owner <> " have ended. Run the command again to get another link."))
                renewed <- resetOwner directory owner
                statuses <- serving directory port (statusesOf port [owner, renewed])
                (name, statuses) @?= (name, [404, 200])
        , testCase "an error at the end of the commit says that the previous links may have ended" . withData $ \directory -> do
            owner <- createOwner directory
            let file = storedPath directory owner
                journal = file <> "-journal"
            command <- executable [dataDirectory directory, publicOrigin] ["reset-owner", identifierOf owner]
            finished <- withConnection file $ \connection -> do
                -- The commit waits for this read, and SQLite can’t remove the journal afterward.
                SQL.execute_ connection "BEGIN DEFERRED"
                _ <- SQL.query_ connection "SELECT count(*) FROM article" :: IO [SQL.Only Int]
                within "the reset did not end in time" . withCreateProcess command $ \_ output errors process -> do
                    awaitFile journal
                    removeFile journal
                    SQL.execute_ connection "ROLLBACK"
                    status <- waitForProcess process
                    Finished status <$> maybe (pure "") ByteString.hGetContents output <*> maybe (pure "") ByteString.hGetContents errors
            finished @?= failed "Storing the new owner link ended with an error, and all previous links to the collection may have ended. Run the command again to get a new one."
            void (resetOwner directory owner)
        , testCase "a collection that can’t be reset gives a message and stays as it is" . withData $ \directory -> do
            let refuses identifier message = runIn directory ["reset-owner", identifier] >>= (@?= failed ("The links were not changed. " <> message))
            refuses someCollection "There is no collection with this identifier."
            forM_
                [ (newerSchema, "This version of Eselsohr does not support the schema version of the collection.")
                , (otherCollection, damagedFile)
                , (writeAheadLog, "The new owner link could not be stored, because the command lacks space or write access, or because the collection is damaged.")
                , (withoutLinks, "The collection has no owner link, because its owner deleted it or because it is damaged.")
                ]
                $ \(changes, message) -> do
                    owner <- createOwner directory
                    let file = storedPath directory owner
                    change file changes
                    before <- ByteString.readFile file
                    refuses (identifierOf owner) message
                    ByteString.readFile file >>= (@?= before)
        ]

resetOwner :: FilePath -> Bearer -> IO Bearer
resetOwner directory owner = do
    finished <- runIn directory ["reset-owner", identifierOf owner]
    (finishedStatus finished, finishedErrors finished) @?= (ExitSuccess, "")
    (introduction, bearer) <- printedOwner finished
    introduction @?= "All previous links to collection " <> identifierOf owner <> " have ended. Its new owner link grants full access to it and cannot be shown again:"
    bearerCollection bearer @?= bearerCollection owner
    pure bearer
