{- |
Module      : ImportTests
Description : Tests of adding the bookmarks of a file

Most tests start with 'articleFixture' and 'otherArticle', and import three new bookmarks beside the URL of 'otherArticle' and a repeated one.
How a file is read is tested in the tests of the domain.
-}
module ImportTests (importTests) where

import Control.Exception (throwIO, try)
import Control.Monad (forM_, when)
import Crypto.Random.Entropy (getEntropy)
import Data.ByteString.Char8 qualified as Char8
import Data.Either (rights)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Text (Text)
import Eselsohr.Article (Article (..), ArticleState (..), renderTags, renderTitle)
import Eselsohr.BookmarkFile (Bookmark (..), readBookmarkFile)
import Eselsohr.Capability
import Eselsohr.SQLite (Connection, Only (..), Value)
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store (AddResult (..), ImportResult (..))
import Eselsohr.Store.SQLite.Articles
import Eselsohr.Store.SQLite.Bearer (bearerHash)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Holder (Holder)
import Eselsohr.Store.SQLite.Import
import Eselsohr.WebUrl (parseWebUrl, renderWebUrl)
import LinkTree
import Numeric.Natural (Natural)
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

importTests :: TestTree
importTests =
    testGroup
        "Import"
        [ testCase "new bookmarks become articles, and the stored ones stay as they are" . withBoth $ \connection owner -> do
            before <- rowsOf connection
            importInto owner 5000 >>= (@?= added [1, 3, 6])

            articles <- filter (`notElem` bothArticles) <$> storedArticles connection
            [(renderWebUrl (articleUrl article), renderTitle (articleTitle article), renderTags (articleTags article), articleState article, articleCreatedAt article, revision) | StoredArticle article revision <- articles]
                @?= [ ("https://example.com/1", "Größe", "", Unread, instant, 0)
                    , ("https://example.com/2", "Two", "", Unread, fromTimestamp 1799999999999999, 0)
                    , ("https://example.com/3", "Three", "books, food", Read, fromTimestamp 1766600000000000, 0)
                    ]
            SQL.query_ connection "SELECT title_folded FROM article WHERE title = 'Größe'" >>= (@?= [Only ("grösse" :: Text)])
            SQL.execute_ connection "DELETE FROM article WHERE url GLOB 'https://example.com/[0-9]'"
            rowsOf connection >>= assertSame before
        , testCase "a repeated import adds only what was deleted in between" . withBoth $ \connection owner -> do
            importInto owner 5000 >>= (@?= added [1, 3, 6])
            SQL.execute_ connection "UPDATE article SET title = 'Edited', title_folded = 'edited', revision = 1 WHERE url = 'https://example.com/1'"
            before <- rowsOf connection
            importInto owner 5 >>= (@?= added [])
            rowsOf connection >>= assertSame before

            SQL.execute_ connection "DELETE FROM article WHERE url = 'https://example.com/2'"
            importInto owner 5 >>= (@?= added [3])
            SQL.query_ connection "SELECT title FROM article WHERE url = 'https://example.com/1'" >>= (@?= [Only ("Edited" :: Text)])
        , testCase "new articles that exceed the quota change nothing" . withBoth $ \connection owner -> do
            before <- rowsOf connection
            forM_ [(4, 2), (2, 0), (1, 0)] $ \(quota, free) ->
                importInto owner quota >>= (@?= notEnough 3 free)
            rowsOf connection >>= assertSame before
            importInto owner 5 >>= (@?= added [1, 3, 6])
        , testCase "an addition that began before an import counts for the quota, and its URL as stored" $
            forM_ [("https://example.com/new", notEnough 3 2), ("https://example.com/1", added [3, 6])] $ \(url, expected) -> withBoth $ \connection owner -> do
                (addition, imported) <- withAnother connection $ \other ->
                    interleaved (\hold -> addArticle (pausedBy owner hold) 5000 (pure newIdentifier) (valid (parseWebUrl url)) (bookmarkTitle newBookmark)) (importInto (through other owner) 5)
                (addition, imported) @?= (Right Accepted, expected)
        , testCase "a link without one of the permissions, for one article, or with limited additions is denied, whatever is imported" . withBoth $ \connection _ -> do
            before <- rowsOf connection
            let denied holder = do
                    importInto holder 5000 >>= (@?= Left StoreDenied)
                    importBookmarks holder 0 (pure newIdentifier) [] >>= (@?= Left StoreDenied) . summarized
            forM_ [ReadArticles, AddArticles, ChangeTags, ChangeReadState] $ \permission -> linkWith connection (without permission) WholeCollection >>= denied
            linkWith connection [minBound .. maxBound] (OneArticle articleIdentifier) >>= denied
            holder <- linkWith connection required WholeCollection
            forM_ [0, 1, 100 :: Int] $ \additions -> do
                SQL.execute connection "UPDATE capability SET additions_left = ? WHERE token_hash = ?" (additions, bearerHash (bearerOf 9))
                denied holder
            SQL.execute connection "DELETE FROM capability WHERE token_hash = ?" (Only (bearerHash (bearerOf 9)))
            rowsOf connection >>= assertSame before

            permitted <- linkWith connection required WholeCollection
            importInto permitted 5000 >>= (@?= added [1, 3, 6])
        , testCase "a failure after some of the articles or tags leaves none" $
            forM_ ["BEFORE INSERT ON article WHEN new.title = 'Three'", "BEFORE INSERT ON article_tag WHEN new.tag = 'food'"] $ \event -> withBoth $ \connection owner -> do
                before <- rowsOf connection
                SQL.execute_ connection ("CREATE TRIGGER failure " <> event <> " BEGIN SELECT RAISE(ABORT, 'failure'); END")
                importInto owner 5000 >>= (@?= Left StoreFault)
                assertAutocommit connection
                rowsOf connection >>= assertSame before
        , testCase "an exception in the middle leaves no article" . withBoth $ \connection owner -> do
            before <- rowsOf connection
            generated <- newIORef (0 :: Int)
            let generate = do
                    count <- atomicModifyIORef' generated (\count -> (count + 1, count))
                    when (count == 2) (throwIO CallbackFailure)
                    randomArticleId getEntropy
            try (summarized <$> importBookmarks owner 5000 generate bookmarks) >>= (@?= Left CallbackFailure)
            rowsOf connection >>= assertSame before
        , testCase "a commit that a lasting read blocks adds nothing" . withBoth $ \connection owner -> do
            before <- rowsOf connection
            withAnother connection $ \reader -> do
                SQL.execute_ reader "BEGIN DEFERRED"
                rowsOf reader >>= assertSame before
                importInto owner 5000 >>= (@?= Left StoreBusy)
                SQL.execute_ reader "ROLLBACK"
            rowsOf connection >>= assertSame before
        ]
  where
    required = [ReadArticles, AddArticles, ChangeTags, ChangeReadState]

-- | Three new bookmarks, one stored URL, one repeated URL, and one invalid one.
bookmarks :: [Bookmark]
bookmarks =
    rights . valid . readBookmarkFile . Char8.unlines $
        [ "<!DOCTYPE NETSCAPE-Bookmark-file-1><A HREF=\"https://example.com/1\">Gr\xc3\xb6\xc3\x9f\&e</A>"
        , "<A HREF=\"https://example.com/other\" ADD_DATE=\"1\" TOREAD=\"1\" TAGS=\"new\">New title</A>"
        , "<A HREF=\"https://example.com/2\" ADD_DATE=\"1800000001\">Two</A>"
        , "<A HREF=\"https://example.com/1\" ADD_DATE=\"1\">Repeated</A>"
        , "<A HREF=\"about:config\">Invalid</A>"
        , "<A HREF=\"https://example.com/3\" ADD_DATE=\"1766600000\" TOREAD=\"0\" TAGS=\"books,food\">Three</A>"
        ]

importInto :: Holder -> Natural -> IO (Either StoreError (Either (Int, Int) [Int]))
importInto holder quota = summarized <$> importBookmarks holder quota (randomArticleId getEntropy) bookmarks

-- | The lines of the bookmarks that were added, or both numbers.
summarized :: Either StoreError ImportResult -> Either StoreError (Either (Int, Int) [Int])
summarized = fmap $ \case
    Imported new -> Right (map bookmarkLine new)
    NotEnoughPlaces new free -> Left (new, free)

added :: [Int] -> Either StoreError (Either (Int, Int) [Int])
added = Right . Right

notEnough :: Int -> Int -> Either StoreError (Either (Int, Int) [Int])
notEnough new free = Right (Left (new, free))

rowsOf :: Connection -> IO [[[Value]]]
rowsOf connection = mapM (SQL.query_ connection) ["SELECT rowid, * FROM article ORDER BY rowid", "SELECT * FROM article_tag", "SELECT rowid, * FROM capability", "SELECT rowid, * FROM capability_permission"]
