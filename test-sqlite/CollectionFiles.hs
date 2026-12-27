{- |
Module      : CollectionFiles
Description : Files of stored collections, for the tests of what commands do with them

'withStored' supplies the collection of 'withTree' with an open connection, 'withStoredFile' without one, and 'withCollections' adds another collection and a directory for backups.
'filledCollection' and 'withFileOf' are for checks of a single file, whose name doesn’t matter.
-}
module CollectionFiles
    ( -- * Stored collections
      withStored
    , withStoredFile
    , withCollections
    , filledCollection
    , longArticles
    , withFileOf
    , pathIn

      -- * Changes
    , change
    , setIdentity
    , addFillers
    , deleteStored
    , duringWrite
    , journalStart
    , journalMagic

      -- * Contents
    , rows
    , contents
    , keepingFiles

      -- * Locks
    , alone
    , withLongLock
    ) where

import Control.Concurrent (threadDelay)
import Control.Monad (filterM, forM, forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder (Builder, byteString, word32BE)
import Data.List (sort)
import Data.Text qualified as Text
import Data.Word (Word32)
import Database.SQLite.Simple (Connection, Only (..), SQLData)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article (ArticleState (..), mkTitle, newArticle, setReadState)
import Eselsohr.Id (CollectionId, parseArticleId)
import Eselsohr.Store.SQLite.Codec (StoredArticle (..), toCollectionBytes)
import Eselsohr.Store.SQLite.Delete (deleteCollection)
import Eselsohr.Store.SQLite.Lock (ExclusiveLock, holdExclusiveLock)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, mkCollectionDirectory)
import Eselsohr.Store.SQLite.Wait (Wait (..), requestWait)
import Eselsohr.WebUrl (parseWebUrl)
import GHC.Stack (HasCallStack)
import LinkTree (holderOf, later, withTree)
import SqliteFixtures
import System.Directory (copyFile, doesFileExist, listDirectory)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty.HUnit ((@?=))

------------------------------------------------------------------------
-- Stored collections
------------------------------------------------------------------------

withStored :: (CollectionDirectory -> Connection -> IO a) -> IO a
withStored use = withTree $ \stored -> do
    directory <- takeDirectory <$> databasePath stored
    root <- requireRight =<< mkCollectionDirectory (osPath directory)
    use root stored

-- | Like 'withStored', but nothing has the file open, for tests that remove, overwrite, or convert it.
withStoredFile :: (CollectionDirectory -> IO a) -> IO a
withStoredFile use = do
    bytes <- withStored $ \root _ -> ByteString.readFile (pathIn root)
    withDirectory $ \_ root -> do
        ByteString.writeFile (pathIn root) bytes
        use root

withCollections :: (CollectionDirectory -> FilePath -> IO a) -> IO a
withCollections use = withStoredFile $ \root -> do
    let neighbor = pathOf root otherCollection
    copyFile (pathIn root) neighbor
    setIdentity otherCollection neighbor
    withSystemTempDirectory "eselsohr-backups" (use root)

-- | The bytes of a collection with every kind of grant and several pages of articles, where the last page of the file belongs to an article.
filledCollection :: IO ByteString
filledCollection = withTree $ \connection -> do
    SQL.withTransaction connection (mapM_ (insertArticle connection) longArticles)
    databasePath connection >>= ByteString.readFile

longArticles :: [StoredArticle]
longArticles =
    [ StoredArticle (setReadState state (newArticle identifier title url (later (toInteger number)))) (toInteger number)
    | (number, state) <- zip [1 .. 12 :: Int] (cycle [Unread, Read])
    , let digits = Text.justifyRight 2 '0' (Text.show number)
          identifier = valid (parseArticleId ("123e4567-e89b-42d3-a456-4266141741" <> digits))
          title = valid (mkTitle ("Article " <> digits <> Text.replicate 200 " é"))
          url = valid (parseWebUrl ("https://example.com/" <> digits))
    ]

-- | Supply a file with these bytes, whose name says nothing about them.
withFileOf :: ByteString -> (FilePath -> IO a) -> IO a
withFileOf bytes use = withDirectory $ \directory _ -> do
    let path = directory </> "copy.sqlite"
    ByteString.writeFile path bytes
    use path

pathIn :: CollectionDirectory -> FilePath
pathIn root = pathOf root collection

------------------------------------------------------------------------
-- Changes
------------------------------------------------------------------------

-- | Run the statements on one connection with the defaults of SQLite, so foreign keys aren’t enforced, and a PRAGMA applies to the statements after it.
change :: [SQL.Query] -> FilePath -> IO ()
change statements path = SQL.withConnection path $ \connection -> forM_ statements $ \statement ->
    SQL.query_ connection statement :: IO [[SQLData]]

setIdentity :: CollectionId -> FilePath -> IO ()
setIdentity identity path = SQL.withConnection path $ \connection ->
    SQL.execute connection "UPDATE collection_meta SET collection_id = ?" (Only (toCollectionBytes identity))

-- | Add 60 articles, whose titles start with “Filler”, on several pages and in another order than the one of their identifiers.
addFillers :: Connection -> IO ()
addFillers stored =
    SQL.execute_ stored $
        "WITH RECURSIVE numbered(n) AS (VALUES (60) UNION ALL SELECT n - 1 FROM numbered WHERE n > 1)"
            <> " INSERT INTO article (id, title, title_folded, url, state, created_at)"
            <> " SELECT unhex(printf('%012x40008%015x', n, n)), printf('Filler %d %0*d', n, 300, n), printf('Filler %d', n), printf('https://example.com/filler/%d', n), 'unread', n FROM numbered"

-- | Delete the collection as its owner, which keeps its file.
deleteStored :: (HasCallStack) => FilePath -> IO ()
deleteStored path = withFileAt path (\connection -> deleteCollection (holderOf connection 1)) >>= (@?= Right (Right ()))

-- | Run an action inside a transaction whose changes are partly in the file already, and undo them afterward.
duringWrite :: Connection -> SQL.Query -> IO a -> IO a
duringWrite stored statement action = do
    -- With so little memory, SQLite writes changed pages to the file before the commit.
    mapM_ (SQL.execute_ stored) ["PRAGMA cache_size = 1", "BEGIN IMMEDIATE", statement]
    action <* SQL.execute_ stored "ROLLBACK"

-- | The first sector of a journal for a database with pages of 4096 bytes, with the number of its records, as described at <https://www.sqlite.org/fileformat2.html#the_rollback_journal>.
journalStart :: Word32 -> ByteString -> Builder
journalStart records database =
    journalMagic
        <> foldMap word32BE [records, 0, pages, 512, 4096] -- No nonce, and the lengths of a sector and a page.
        <> byteString (ByteString.replicate (512 - 28) 0)
  where
    pages = fromIntegral (ByteString.length database `div` 4096)

-- | The bytes at the start of a journal, which also follow the name of the file that lists several journals.
journalMagic :: Builder
journalMagic = byteString (ByteString.pack [0xd9, 0xd5, 0x05, 0xf9, 0x20, 0xa1, 0x63, 0xd7])

------------------------------------------------------------------------
-- Contents
------------------------------------------------------------------------

-- | All rows of all tables, with the numbers by which SQLite orders them.
rows :: Connection -> IO [[[SQLData]]]
rows connection =
    forM
        [ "SELECT rowid, * FROM collection_meta"
        , "SELECT rowid, * FROM article"
        , "SELECT * FROM article_tag"
        , "SELECT rowid, * FROM capability"
        , "SELECT rowid, * FROM capability_permission"
        ]
        (SQL.query_ connection)

-- | Every file in a directory with its bytes, except the lock, which GHC doesn’t open twice.
contents :: CollectionDirectory -> IO [(FilePath, ByteString)]
contents root = do
    names <- filter (/= "lock") . sort <$> listDirectory (directoryOf root)
    files <- filterM doesFileExist (map (directoryOf root </>) names)
    forM files $ \path -> (path,) <$> ByteString.readFile path

-- | Check that an action adds, changes, and removes no file. Directories and the lock don’t count.
keepingFiles :: (HasCallStack) => CollectionDirectory -> IO a -> IO a
keepingFiles root action = do
    before <- contents root
    action <* (contents root >>= assertSame before)

------------------------------------------------------------------------
-- Locks
------------------------------------------------------------------------

-- | The lock that a command holds while no server runs. It lasts until the tests end, so each directory can give it only once.
alone :: (HasCallStack) => CollectionDirectory -> IO ExclusiveLock
alone root = holdExclusiveLock root >>= requireRight

-- | Hold a lock while an action waits for it, for longer than a request would.
withLongLock :: (HasCallStack) => Connection -> SQL.Query -> IO a -> IO a
withLongLock stored begin action = do
    SQL.execute_ stored begin
    blockedUntil (threadDelay (ceiling (1.4 * waitSeconds requestWait * 1000000)) >> SQL.execute_ stored "ROLLBACK") action
