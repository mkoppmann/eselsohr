{- |
Module      : CollectionDeletionTests
Description : Protected deletion tests of a whole collection

'collectionDeletionTests' delete the collection of 'grantTree' with the bearer of each of its grants, of which only the owner’s succeeds.
A deletion leaves the identity and the schema version of an intact file, also if rows were malformed or referred to nothing, and every bearer is denied afterward like an unknown one.
As a comparison, no other operation of the owner leaves a collection without its owner grant.

Real connections with barriers cover operations that begin before a deletion or wait for it, and a connection that has the file open for the whole time.
A deletion that fails, is cancelled, or can’t commit leaves every row in place.
-}
module CollectionDeletionTests (collectionDeletionTests) where

import Control.Concurrent (forkFinally, killThread, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (AsyncException (..), bracket, fromException, throwIO)
import Control.Monad (forM_, void, (>=>))
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime)
import Data.Tree (Tree (..))
import Database.SQLite.Simple (Connection, Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article (Article (..), ArticleState (..), renderTag, renderTitle, tagList)
import Eselsohr.Capability (GrantSnapshot (..))
import Eselsohr.Id (ArticleId, parseArticleId)
import Eselsohr.Listing (Filter (..), View (..))
import Eselsohr.Store.SQLite.Articles (StoreError (..), addArticle, changeReadState, deleteArticle, listArticles, previewAddition, readArticle)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Delete (deleteCollection)
import Eselsohr.Store.SQLite.Descendants (listLinks, revokeLink)
import Eselsohr.Store.SQLite.Grants (describeGrant)
import Eselsohr.Store.SQLite.Open (withExistingFile)
import Eselsohr.WebUrl (WebUrl, parseWebUrl, renderWebUrl)
import LinkTree
import SqliteFixtures
import System.Directory (listDirectory)
import System.FilePath (takeDirectory, takeFileName)
import System.Posix.Files (fileID, getFileStatus)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))
import Prelude hiding (reads)

collectionDeletionTests :: TestTree
collectionDeletionTests = testGroup "Deletion of a collection" [resultTests, orderTests, failureTests]

------------------------------------------------------------------------
-- Results
------------------------------------------------------------------------

resultTests :: TestTree
resultTests =
    testGroup
        "Results"
        ( [ testCase ("link " <> show number <> " can’t delete the collection") . withTree $ \connection -> do
                deleteCollection connection (bearerOf number) (pure instant) >>= (@?= Left StoreDenied)
                assertComplete connection
          | number <- [2 .. 7]
          ]
            <> [ testCase "the owner leaves an intact file without articles and grants" . withTree $ \connection -> do
                    deleteCollection connection (bearerOf 1) (pure instant) >>= (@?= Right ())
                    assertDeleted connection
               , testCase "malformed rows and those that refer to nothing are deleted too"
                    $ forM_
                        [ ["UPDATE article SET title = ' ' || title, url = 'invalid ' || hex(id)"]
                        , ["UPDATE capability SET petname = '', depth = 4 WHERE depth = 3"]
                        , ["UPDATE capability SET parent_id = (SELECT id FROM capability WHERE depth = 3) WHERE depth = 2 AND petname = 'Tablet'"]
                        , ["UPDATE capability SET parent_id = zeroblob(16) WHERE depth = 3", "INSERT INTO capability_permission (capability_id, permission) VALUES (zeroblob(16), 'read')"]
                        , ["UPDATE capability SET parent_id = (SELECT id FROM capability WHERE depth = 2 AND scope_article_id IS NULL) WHERE depth = 1 AND petname = 'Tablet'"]
                        , ["UPDATE capability SET parent_id = zeroblob(16) WHERE depth = 2 AND scope_article_id IS NULL"]
                        , ["DELETE FROM article"]
                        , ["INSERT INTO article_tag (article_id, tag) VALUES (zeroblob(16), ' Malformed ')"]
                        ]
                    $ \damage -> withTree $ \connection -> do
                        SQL.execute_ connection "PRAGMA foreign_keys = OFF"
                        mapM_ (SQL.execute_ connection) damage
                        SQL.execute_ connection "PRAGMA foreign_keys = ON"
                        deleteCollection connection (bearerOf 1) (pure instant) >>= (@?= Right ())
                        assertDeleted connection
               , testCase "every bearer is denied afterward, like an unknown one" . withTree $ \connection -> do
                    deleteCollection connection (bearerOf 1) (pure instant) >>= (@?= Right ())
                    forM_ [1 .. 8] $ \number ->
                        forM_ (("deletion", \again clock -> deleteCollection again (bearerOf number) clock) : reads number <> writes number) $ \(name, operation) -> do
                            result <- operation connection (pure instant)
                            (number, name, result) @?= (number, name, Left StoreDenied)
                    assertDeleted connection
               , testCase "the file doesn’t contain the deleted values anymore" . withTreeFile $ \path connection -> do
                    let values =
                            concat
                                [ map encodeUtf8 ([renderTitle (articleTitle article), foldText (renderTitle (articleTitle article)), renderWebUrl (articleUrl article)] <> map renderTag (tagList (articleTags article)))
                                | StoredArticle article _ <- [articleFixture, otherArticle]
                                ]
                                <> map storedTokenHash (toList grantTree)
                        contained = (\file -> map (`ByteString.isInfixOf` file) values) <$> ByteString.readFile path
                    contained >>= (@?= map (const True) values)
                    deleteCollection connection (bearerOf 1) (pure instant) >>= (@?= Right ())
                    contained >>= (@?= map (const False) values)
               , testCase "no other operation of the owner removes the owner grant" . withTree $ \connection -> do
                    forM_ (reads 1 <> writes 1) $ \(name, operation) -> do
                        operation connection (pure instant) >>= either (assertFailure . ((name <> ": ") <>) . show) pure
                    forM_ [articleIdentifier, newIdentifier] $ deleteArticle connection (bearerOf 1) (pure instant) >=> (@?= Right ())
                    forM_ [2 .. 9] $ \number -> void (revokeLink connection (bearerOf 1) (pure instant) (identifierOf number))
                    revokeLink connection (bearerOf 1) (pure instant) (identifierOf 1) >>= (@?= Left StoreDenied)

                    SQL.query_ connection "SELECT count(*) FROM article" >>= (@?= [Only (0 :: Int)])
                    remaining <- storedGrants connection
                    assertSame True (rootLabel grantTree `elem` remaining)
               ]
        )

------------------------------------------------------------------------
-- Other connections
------------------------------------------------------------------------

orderTests :: TestTree
orderTests =
    testGroup
        "Order with other operations"
        [ testCase "writes that wait for a deletion are denied" $
            forM_ (writes 5) $ \(name, write) -> withTreeFile $ \path connection -> do
                result <- withExistingFile path $ \other ->
                    interleaved (deleteCollection connection (bearerOf 1)) (write other (pure instant))
                (deleted, written) <- requireRight result
                (name, deleted, written) @?= (name, Right (), Left StoreDenied)
                assertDeleted connection
        , testCase "a second deletion that waits for the first one is denied" . withTreeFile $ \path connection -> do
            result <- withExistingFile path $ \other ->
                interleaved (deleteCollection connection (bearerOf 1)) (deleteCollection other (bearerOf 1) (pure instant))
            requireRight result >>= (@?= (Right (), Left StoreDenied))
            assertDeleted connection
        , testCase "reads that wait for a deletion are denied" $
            forM_ (reads 5) $ \(name, readStored) -> withTreeFile $ \path connection ->
                deletingWhileRead path connection $ \release finished -> do
                    result <- withExistingFile path $ \other -> do
                        awaitBlocked other
                        blockedUntil release (readStored other (pure instant))
                    (name, result) @?= (name, Right (Left StoreDenied))
                    finished >>= (@?= Right ())
        , testCase "operations that began before a deletion finish, and it deletes what they stored" $
            forM_ (reads 5 <> writes 5) $ \(name, operation) -> withTreeFile $ \path connection -> do
                result <- withExistingFile path $ \other ->
                    interleaved (operation other) (deleteCollection connection (bearerOf 1) (pure instant))
                (finished, deleted) <- requireRight result
                (name, finished, deleted) @?= (name, Right (), Right ())
                assertDeleted connection
        , testCase "a connection that is open during a deletion keeps its file" . withTreeFile $ \path connection -> do
            before <- fileID <$> getFileStatus path
            SQL.withConnection path $ \idle -> do
                complete <- rowCounts idle
                deletingWhileRead path connection $ \release finished -> do
                    requireRight =<< withExistingFile path awaitBlocked
                    release
                    finished >>= (@?= Right ())
                complete @?= completeCounts
                rowCounts idle >>= (@?= [0, 0, 0, 0])

            getFileStatus path >>= (@?= before) . fileID
            listDirectory (takeDirectory path) >>= (@?= [takeFileName path])
        ]

{- | Start a deletion whose commit has to wait for a transaction that has read every row.
The first action ends this transaction, after checking that it still reads the same, and the second one waits for the result of the deletion.
-}
deletingWhileRead :: FilePath -> Connection -> (IO () -> IO (Either StoreError ()) -> IO a) -> IO a
deletingWhileRead path connection use = SQL.withConnection path $ \reader -> do
    finished <- newEmptyMVar
    SQL.execute_ reader "BEGIN DEFERRED"
    before <- rowCounts reader
    let release = do
            rowCounts reader >>= (@?= before)
            SQL.execute_ reader "ROLLBACK"
    bracket (forkFinally (deleteCollection connection (bearerOf 1) (pure instant)) (putMVar finished)) killThread $ \_ ->
        use release (await (takeMVar finished) >>= either throwIO pure)

------------------------------------------------------------------------
-- Failures
------------------------------------------------------------------------

failureTests :: TestTree
failureTests =
    testGroup
        "Failures"
        [ testCase "a failure in the last statement keeps every row" . withTree $ \connection -> do
            SQL.execute_ connection "CREATE TEMP TRIGGER failing BEFORE DELETE ON main.article BEGIN SELECT RAISE(ABORT, 'failed'); END"
            deleteCollection connection (bearerOf 1) (pure instant) >>= (@?= Left StoreFault)
            assertComplete connection
        , testCase "a cancellation before the commit keeps every row" . withTreeFile $ \path connection -> do
            finished <- newEmptyMVar
            SQL.withConnection path $ \reader -> do
                SQL.execute_ reader "BEGIN DEFERRED"
                rowCounts reader >>= (@?= completeCounts)
                bracket (forkFinally (deleteCollection connection (bearerOf 1) (pure instant)) (putMVar finished)) killThread $ \worker -> do
                    -- New reads are only kept out after every row has been deleted and the commit waits.
                    requireRight =<< withExistingFile path awaitBlocked
                    killThread worker
                    outcome <- await (takeMVar finished)
                    either ((@?= Just ThreadKilled) . fromException) (const (assertFailure "the deletion was not cancelled")) outcome
                SQL.execute_ reader "ROLLBACK"
            assertComplete connection
        , testCase "a commit that a lasting read blocks keeps every row" . withTreeFile $ \path connection -> do
            SQL.withConnection path $ \reader -> do
                SQL.execute_ reader "BEGIN DEFERRED"
                rowCounts reader >>= (@?= completeCounts)
                await (deleteCollection connection (bearerOf 1) (pure instant)) >>= (@?= Left StoreBusy)
                SQL.execute_ reader "ROLLBACK"
            assertComplete connection
        ]

------------------------------------------------------------------------
-- Operations
------------------------------------------------------------------------

type NamedOperation = (String, Connection -> IO UTCTime -> IO (Either StoreError ()))

-- | Every operation except the deletion, which all succeed for a valid link with every permission on the collection.
reads, writes :: Int -> [NamedOperation]
reads number =
    [ ("description", \connection clock -> void <$> describeGrant connection (bearerOf number) clock)
    , ("article", \connection clock -> void <$> readArticle connection (bearerOf number) clock articleIdentifier)
    , ("list", \connection clock -> void <$> listArticles connection (bearerOf number) clock (View Everything 1) Nothing)
    , ("preview", \connection clock -> void <$> previewAddition connection (bearerOf number) clock 5000 newUrl)
    , ("links", \connection clock -> void <$> listLinks connection (bearerOf number) clock)
    ]
writes number =
    writesOf number
        <> [ ("addition", \connection clock -> void <$> addArticle connection (bearerOf number) clock 5000 (pure newIdentifier) newUrl (articleTitle (storedArticle articleFixture)))
           , ("read state", \connection clock -> void <$> changeReadState connection (bearerOf number) clock otherIdentifier Read 0)
           , ("article deletion", \connection clock -> deleteArticle connection (bearerOf number) clock otherIdentifier)
           ]

newIdentifier :: ArticleId
newIdentifier = either (error . show) id (parseArticleId "123e4567-e89b-42d3-a456-426614174011")

newUrl :: WebUrl
newUrl = either (error . show) id (parseWebUrl "https://example.com/new")

------------------------------------------------------------------------
-- Assertions
------------------------------------------------------------------------

-- | The numbers of articles, their tags, grants, and permissions, whatever they contain.
rowCounts :: Connection -> IO [Int]
rowCounts connection = concat <$> SQL.query_ connection "SELECT (SELECT count(*) FROM article), (SELECT count(*) FROM article_tag), (SELECT count(*) FROM capability), (SELECT count(*) FROM capability_permission)"

completeCounts :: [Int]
completeCounts = [2, sum (length . tagList . articleTags . storedArticle <$> [articleFixture, otherArticle]), length grantTree, sum (Set.size . grantPermissions . storedGrant <$> grantTree)]

-- | The file is intact and has its identity and schema version, but neither articles nor grants.
assertDeleted :: Connection -> Assertion
assertDeleted connection = do
    rowCounts connection >>= (@?= [0, 0, 0, 0])
    SQL.query_ connection "SELECT collection_id FROM collection_meta" >>= (@?= [Only collectionBytes])
    SQL.query_ connection "PRAGMA user_version" >>= (@?= [Only (1 :: Int)])
    SQL.query_ connection "PRAGMA integrity_check" >>= (@?= [Only ("ok" :: Text)])
    assertAutocommit connection

-- | Nothing of the tree or its articles has changed.
assertComplete :: Connection -> Assertion
assertComplete connection = do
    storedGrants connection >>= assertSame (toList grantTree)
    articles <- SQL.query_ connection (selectArticles <> " ORDER BY rowid") >>= mapM (requireRight . fromArticleRow)
    assertSame [articleFixture, otherArticle] articles
    assertAutocommit connection
