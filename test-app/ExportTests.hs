{- |
Module      : ExportTests
Description : Tests of the command export
-}
module ExportTests (exportTests) where

import Control.Monad (forM_, (>=>))
import Data.ByteString.Char8 qualified as Char8
import Data.Text.Encoding (encodeUtf8)
import Database (withConnection)
import Eselsohr.SQLite qualified as SQL
import Executable
import RunningServer
import System.Exit (ExitCode (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

exportTests :: TestTree
exportTests =
    testGroup
        "Exporting the articles"
        [ testCase "an export beside a running server contains the articles and nothing else" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            exportOf directory owner >>= (@?= Finished ExitSuccess (document []) "")
            exported <- serving directory port $ do
                forM_ ["first", "%C3%BCber"] $ add port owner >=> (@?= 303)
                exportOf directory owner

            times <- withConnection (storedPath directory owner) (`SQL.query_` "SELECT created_at / 1000000 FROM article ORDER BY created_at DESC") :: IO [SQL.Only Int]
            let bookmark (name, title) (SQL.Only seconds) = "<DT><A HREF=\"https://example.com/" <> name <> "\" ADD_DATE=\"" <> Char8.pack (show seconds) <> "\" TOREAD=\"1\">" <> title <> "</A>"
                bookmarks = zipWith bookmark [("%C3%BCber", encodeUtf8 "\252ber"), ("first", "first")] times
            exported @?= Finished ExitSuccess (document (["<DT><H3>Unread</H3>", "<DL><p>"] <> bookmarks <> ["</DL><p>"])) ""
        , testCase "an export waits longer than a request for a blocked collection" . withData $ \directory -> do
            owner <- createOwner directory
            withConnection (storedPath directory owner) $ \connection -> do
                SQL.execute_ connection "BEGIN EXCLUSIVE"
                exported <- releasedLate (SQL.execute_ connection "ROLLBACK") (exportOf directory owner)
                exported @?= Finished ExitSuccess (document []) ""
        , testCase "an output that accepts nothing is an error" . withData $ \directory -> do
            owner <- createOwner directory
            forM_ brokenOutputs $ \(name, withOutput) -> do
                finished <- withOutput $ \output -> runInto output directory ["export", identifierOf owner]
                (name, finished) @?= (name, failed "The articles could not be written completely. Delete what was written.")
        , testCase "a collection without a usable copy or with a malformed article gives a message and no output" . withData $ \directory -> do
            let refuses identifier message = runIn directory ["export", identifier] >>= (@?= failed ("Nothing was exported. " <> message))
            refuses someCollection "There is no collection with this identifier."
            owner <- createOwner directory
            change (storedPath directory owner) ["INSERT INTO article (id, title, title_folded, url, state, created_at) VALUES (zeroblob(16), 'title', 'title', 'https://example.com/', 'unread', 0)"]
            refuses (identifierOf owner) "The collection is damaged."
            change (storedPath directory owner) ("DELETE FROM article" : withoutLinks)
            refuses (identifierOf owner) "The collection has no owner link, because its owner deleted it."
        ]
  where
    exportOf directory owner = runIn directory ["export", identifierOf owner]
    document entries =
        Char8.unlines $
            ["<!DOCTYPE NETSCAPE-Bookmark-file-1>", "<META HTTP-EQUIV=\"Content-Type\" CONTENT=\"text/html; charset=UTF-8\">", "<TITLE>Bookmarks</TITLE>", "<H1>Bookmarks</H1>", "<DL><p>"]
                <> entries
                <> ["</DL><p>"]
