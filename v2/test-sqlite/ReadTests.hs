{- |
Module      : ReadTests
Description : Protected article read tests

'readTests' checks that stored grants authorize exactly the requested article or the lists of the collection, and that returned articles retain their revisions.
Cases also cover malformed storage, grant changes between transactions, and the transaction clock.

Concurrency and failure tests check lock release, rollback, cancellation, and preservation of the caller's exception masking state.
-}
module ReadTests (readTests) where

import BearerTests (goldenDigest, goldenToken, otherDigest, otherToken, zeroDigest, zeroToken)
import Control.Concurrent (forkFinally, killThread, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (AsyncException (..), MaskingState (..), bracket, bracket_, fromException, getMaskingState, mask_, throwIO, try)
import Control.Monad (forM_, void)
import Data.Bifunctor (bimap)
import Data.ByteString qualified as ByteString
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection (..), Only (..))
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3 qualified as SQLite
import Database.SQLite3.Direct qualified as Direct
import Eselsohr.Article (Article (..), parseTags)
import Eselsohr.Capability
import Eselsohr.Id
import Eselsohr.Listing (Filter (..), Listing (..), unlimited)
import Eselsohr.Store.SQLite.Articles
import Eselsohr.Store.SQLite.Bearer (Bearer, parseBearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Open (withExistingFile)
import Eselsohr.Store.SQLite.Schema (initializeSchema)
import Eselsohr.WebUrl (WebUrl, parseWebUrl)
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

readTests :: TestTree
readTests = testGroup "Protected read" [authorityTests, storageTests, transactionTests]

------------------------------------------------------------------------
-- Authority and sealed scope
------------------------------------------------------------------------

authorityTests :: TestTree
authorityTests =
    testGroup
        "Authority and sealed scope"
        [ testCase "named owner operation returns articles with unchanged revisions" . withReadDatabase $ \_ connection bearer -> do
            listAt connection bearer >>= assertSame (Right [articleFixture, secondArticle])
            readAt connection bearer articleIdentifier >>= assertSame (Right (Just articleFixture))
            assertAutocommit connection
        , testCase "authorized missing articles and empty collections return nothing" . withReadDatabase $ \_ connection bearer -> do
            missing <- requireRight (parseArticleId "123e4567-e89b-42d3-a456-426614174099")
            readAt connection bearer missing >>= assertSame (Right Nothing)

            SQL.execute_ connection "DELETE FROM article"
            listAt connection bearer >>= assertSame (Right [])
        , testCase "a child reads exactly its article and no list" . withReadDatabase $ \_ connection _ -> do
            insertGrant connection collection readChild
            bearer <- requireRight (parseBearer zeroToken)
            readAt connection bearer articleIdentifier >>= assertSame (Right (Just articleFixture))
            readAt connection bearer (articleId (storedArticle secondArticle)) >>= assertLeft StoreDenied
            assertAutocommit connection
            listAt connection bearer >>= assertLeft StoreDenied
            assertAutocommit connection
        , testCase "each sealed article stays intact after checking another request" . withReadDatabase $ \_ connection bearer -> do
            result <-
                requireRight
                    =<< runReadTransaction
                        connection
                        bearer
                        (pure instant)
                        ( do
                            firstRequest <- checkRead articleIdentifier
                            secondRequest <- checkRead (articleId (storedArticle secondArticle))

                            firstResult <- selectArticle firstRequest
                            secondResult <- selectArticle secondRequest
                            pure (firstResult, secondResult)
                        )

            expected <- requireRight ((,) <$> toArticleRow articleFixture <*> toArticleRow secondArticle)
            assertSame (bimap Just Just expected) result
        , testCase "unknown and add-only bearers deny before any article query" . withReadDatabase $ \_ connection _ -> do
            bearer <- requireRight (parseBearer zeroToken)
            SQL.execute_ connection "PRAGMA foreign_keys = OFF"
            SQL.execute_ connection "DROP TABLE article"
            SQL.execute_ connection "PRAGMA foreign_keys = ON"
            readAt connection bearer articleIdentifier >>= assertLeft StoreDenied
            listAt connection bearer >>= assertLeft StoreDenied
            let contributor = readChild{storedGrant = (storedGrant readChild){grantScope = WholeCollection collection, grantPermissions = Set.singleton AddArticles}}
            SQL.execute_ connection "PRAGMA foreign_keys = OFF"
            insertGrant connection collection contributor
            SQL.execute_ connection "PRAGMA foreign_keys = ON"
            readAt connection bearer articleIdentifier >>= assertLeft StoreDenied
            listAt connection bearer >>= assertLeft StoreDenied
            assertAutocommit connection
        , testCase "unselected malformed articles are not loaded" . forM_ ["''", "CAST(x'ff' AS TEXT)"] $ \title -> withReadDatabase $ \_ connection bearer -> do
            SQL.execute_ connection "PRAGMA ignore_check_constraints = ON"
            SQL.execute connection ("UPDATE article SET title = " <> title <> " WHERE id = ?") . Only =<< requireRight (toArticleBytes (articleId (storedArticle secondArticle)))
            readAt connection bearer articleIdentifier >>= assertSame (Right (Just articleFixture))
            listAt connection bearer >>= assertLeft StoreCorrupt
        , testCase "the clock is sampled inside each transaction with strict expiry" . withReadDatabase $ \_ connection _ -> do
            insertGrant connection collection readChild
            bearer <- requireRight (parseBearer zeroToken)
            calls <- newIORef (0 :: Int)

            forM_ [(fromTimestamp 1999999, True), (deadline, False), (fromTimestamp 2000001, False)] $ \(now, allowed) -> do
                let clock = do
                        Direct.getAutoCommit (connectionHandle connection) >>= (@?= False)
                        modifyIORef' calls (+ 1)
                        pure now

                result <- readWithClock clock connection bearer articleIdentifier
                if allowed then assertSame (Right (Just articleFixture)) result else assertLeft StoreDenied result

            readIORef calls >>= (@?= 3)
        , testCase "four delegation edges load and validate successfully" . withReadDatabase $ \_ connection _ -> do
            installChain connection
            bearer <- requireRight (parseBearer zeroToken)
            listAt connection bearer >>= assertSame (Right [articleFixture, secondArticle])
        , testCase "a sixth grant is not loaded beyond the ancestry bound" . withReadDatabase $ \_ connection _ -> do
            installChain connection
            let extra = GrantSnapshot (chainId 9) (Just rootIdentifier) (WholeCollection collection) (Set.fromList [ReadArticles, Delegate]) (Just deadline) 1
            insertGrant connection collection (StoredGrant extra (ByteString.replicate 32 9) Nothing)
            identifier <- requireRight (toCapabilityBytes (chainId 9))
            SQL.execute connection "UPDATE capability SET parent_id = ? WHERE depth = 1 AND id <> ?" (identifier, identifier)
            SQL.execute_ connection "UPDATE capability SET petname = CAST(x'ff' AS TEXT) WHERE parent_id IS NULL"
            bearer <- requireRight (parseBearer zeroToken)
            await (listAt connection bearer) >>= assertLeft StoreDenied
        , testCase "missing, cyclic, expired, and non-attenuating ancestors deny" $
            forM_ chainCorruptions $ \mutation -> withReadDatabase $ \_ connection _ -> do
                installChain connection
                SQL.execute_ connection "PRAGMA foreign_keys = OFF"
                SQL.execute_ connection mutation
                SQL.execute_ connection "PRAGMA foreign_keys = ON"
                bearer <- requireRight (parseBearer zeroToken)
                await (listAt connection bearer) >>= assertLeft StoreDenied
                assertAutocommit connection
        , testCase "two files bind repeated article and grant IDs to their own bearer" . withReadDatabase $ \_ first firstBearer ->
            withEmptyDatabaseFor otherCollection $ \_ _ second -> do
                requireRight =<< initializeSchema second otherCollection
                let otherArticle = articleFixture{storedRevision = 19}
                    root = rootFixture{storedGrant = (storedGrant rootFixture){grantScope = WholeCollection otherCollection}, storedTokenHash = otherDigest}
                insertArticle second otherArticle
                insertGrant second otherCollection root
                secondBearer <- requireRight (parseBearer otherToken)

                readAt first firstBearer articleIdentifier >>= assertSame (Right (Just articleFixture))
                readAt second secondBearer articleIdentifier >>= assertSame (Right (Just otherArticle))

                listAt second firstBearer >>= assertLeft StoreCorrupt
        ]

------------------------------------------------------------------------
-- Stored state
------------------------------------------------------------------------

storageTests :: TestTree
storageTests =
    testGroup
        "Stored state"
        [ testCase "metadata and version are rechecked on every read" . withReadDatabase $ \_ connection bearer -> do
            SQL.execute_ connection "PRAGMA user_version = 2"
            listAt connection bearer >>= assertLeft StoreFault
            SQL.execute connection "UPDATE collection_meta SET collection_id = ?" . Only =<< requireRight (toCollectionBytes otherCollection)
            listAt connection bearer >>= assertLeft StoreCorrupt
            assertAutocommit connection
        , testCase "multiple roots are corruption" . withReadDatabase $ \_ connection bearer -> do
            SQL.execute_ connection "DROP INDEX one_root"
            insertGrant connection collection rootFixture{storedGrant = (storedGrant rootFixture){grantId = chainId 9}}
            listAt connection bearer >>= assertLeft StoreCorrupt
        , testCase "duplicate matches of any ancestor are corruption" . forM_ [0 .. 3 :: Int] $ \depth -> withReadDatabase $ \_ connection _ -> do
            installChain connection
            SQL.execute_ connection "PRAGMA foreign_keys = OFF"
            SQL.execute_ connection "CREATE TABLE copy AS SELECT * FROM capability"
            SQL.execute_ connection "DROP TABLE capability"
            SQL.execute_ connection "CREATE TABLE capability AS SELECT * FROM copy"
            SQL.execute connection "INSERT INTO capability SELECT * FROM copy WHERE depth = ?" (Only depth)
            SQL.execute_ connection "PRAGMA foreign_keys = ON"
            bearer <- requireRight (parseBearer zeroToken)
            listAt connection bearer >>= assertLeft StoreCorrupt
        , testCase "malformed parent permissions and grant fields are corruption" $
            forM_ ["UPDATE capability_permission SET permission = 'unknown' WHERE permission = 'read' AND capability_id = (SELECT id FROM capability WHERE depth = 2)", "UPDATE capability SET petname = CAST(x'ff' AS TEXT) WHERE depth = 2", "UPDATE capability SET depth = 99 WHERE depth = 2"] $ \mutation -> withReadDatabase $ \_ connection _ -> do
                installChain connection
                SQL.execute_ connection "PRAGMA ignore_check_constraints = ON"
                SQL.execute_ connection mutation
                bearer <- requireRight (parseBearer zeroToken)
                listAt connection bearer >>= assertLeft StoreCorrupt
                assertAutocommit connection
        , testCase "an unknown permission beside all known ones is corruption" . forM_ [2, 4 :: Int] $ \depth -> withReadDatabase $ \_ connection _ -> do
            installChain connection
            SQL.execute_ connection "PRAGMA ignore_check_constraints = ON"
            SQL.execute connection "DELETE FROM capability_permission WHERE capability_id = (SELECT id FROM capability WHERE depth = ?)" (Only depth)
            -- The unknown one sorts last, so a query for only as many rows as there are permissions would miss it.
            SQL.execute connection "INSERT INTO capability_permission SELECT (SELECT id FROM capability WHERE depth = ?), permission FROM (SELECT permission FROM capability_permission JOIN capability ON capability_id = id WHERE depth = 0 UNION SELECT 'zzz')" (Only depth)
            [Only count] <- SQL.query connection "SELECT count(*) FROM capability_permission JOIN capability ON capability_id = id WHERE depth = ?" (Only depth)
            count @?= (10 :: Int)
            bearer <- requireRight (parseBearer zeroToken)
            listAt connection bearer >>= assertLeft StoreCorrupt
        , testCase "duplicate article IDs fail both reads" . withReadDatabase $ \_ connection bearer -> do
            loosenArticles connection
            SQL.execute_ connection "INSERT INTO article SELECT * FROM copy"
            listAt connection bearer >>= assertLeft StoreCorrupt
            readAt connection bearer articleIdentifier >>= assertLeft StoreCorrupt
        , testCase "malformed article values, SQL types, UTF-8, and revisions fail wholly" $
            forM_ ["UPDATE article SET title = ''", "UPDATE article SET url = 'invalid'", "UPDATE article SET state = 'unknown'", "UPDATE article SET title = CAST(x'ff' AS TEXT)", "UPDATE article SET created_at = 'private stored value'", "UPDATE article SET revision = -1", "UPDATE article SET revision = 1.5", "UPDATE article SET id = x'00'", "UPDATE article_tag SET tag = upper(tag)", "UPDATE article_tag SET tag = tag || ' '", "INSERT INTO article_tag SELECT id, CAST(x'ff' AS TEXT) FROM article", "INSERT INTO article_tag SELECT id, 'tag ' || column1 FROM article, (VALUES (1), (2), (3), (4), (5), (6), (7), (8), (9))"] $ \mutation -> withReadDatabase $ \_ connection bearer -> do
                loosenArticles connection
                SQL.execute_ connection "PRAGMA foreign_keys = OFF"
                SQL.execute_ connection mutation
                SQL.execute_ connection "PRAGMA foreign_keys = ON"
                listAt connection bearer >>= assertLeft StoreCorrupt
                assertAutocommit connection
        , testCase "missing article storage is a fault after authorization" . withReadDatabase $ \_ connection bearer -> do
            SQL.execute_ connection "DROP TABLE article"
            listAt connection bearer >>= assertLeft StoreFault
            assertAutocommit connection
        ]

------------------------------------------------------------------------
-- Transaction lifetime
------------------------------------------------------------------------

transactionTests :: TestTree
transactionTests =
    testGroup
        "Transaction lifetime"
        [ testCase "an existing transaction and its writes are untouched" . withReadDatabase $ \_ connection bearer ->
            bracket_ (SQL.execute_ connection "BEGIN") (SQL.execute_ connection "ROLLBACK") $ do
                SQL.execute_ connection "UPDATE article SET revision = 42"
                listAt connection bearer >>= assertLeft StoreTransactionActive
                Direct.getAutoCommit (connectionHandle connection) >>= (@?= False)
                SQL.query_ connection "SELECT DISTINCT revision FROM article" >>= (@?= [Only (42 :: Int)])
        , testCase "changed connection settings are rejected without a transaction" $
            forM_ ["PRAGMA foreign_keys = OFF", "PRAGMA trusted_schema = ON", "PRAGMA busy_timeout = 100", "PRAGMA journal_mode = OFF"] $ \setting -> withReadDatabase $ \_ connection bearer -> do
                void (SQL.query_ connection setting :: IO [[SQLite.SQLData]])
                listAt connection bearer >>= assertLeft StoreFault
                assertAutocommit connection
        , testCase "a read waits for another connection's commit and sees its changes" . withReadDatabase $ \path connection bearer ->
            SQL.withConnection path $ \writer -> do
                SQL.execute_ writer "BEGIN EXCLUSIVE"
                SQL.execute_ writer "UPDATE article SET revision = 42"
                blockedUntil (SQL.execute_ writer "COMMIT") (readAt connection bearer articleIdentifier)
                    >>= assertSame (Right (Just articleFixture{storedRevision = 42}))
                assertAutocommit connection
        , testCase "a connection that has read nothing yet waits as well" . withReadDatabase $ \path connection bearer ->
            void . requireRight
                =<< withExistingFile
                    path
                    ( \fresh -> do
                        SQL.execute_ connection "BEGIN EXCLUSIVE"
                        blockedUntil (SQL.execute_ connection "ROLLBACK") (readAt fresh bearer articleIdentifier) >>= assertSame (Right (Just articleFixture))
                    )
        , testCase "lasting exclusive contention returns Busy and retains no transaction" . withReadDatabase $ \path connection bearer -> do
            SQL.withConnection path $ \holder -> bracket_ (SQL.execute_ holder "BEGIN EXCLUSIVE") (SQL.execute_ holder "ROLLBACK") $ do
                await (listAt connection bearer) >>= assertLeft StoreBusy
                assertAutocommit connection
            readAt connection bearer articleIdentifier >>= assertSame (Right (Just articleFixture))
        , testCase "authorization clock preserves caller masking state" . withReadDatabase $ \_ connection bearer -> do
            let check expected = do
                    let clock = getMaskingState >>= (@?= expected) >> pure instant
                    result <- readWithClock clock connection bearer articleIdentifier
                    assertSame (Right (Just articleFixture)) result
                    assertAutocommit connection

            check Unmasked
            mask_ (check MaskedInterruptible)
        , testCase "unexpected clock exceptions propagate after cleanup" . withReadDatabase $ \_ connection bearer -> do
            result <- try @CallbackFailure (listWithClock (throwIO CallbackFailure) connection bearer)
            case result of
                Left CallbackFailure -> pure ()
                Right _ -> assertFailure "unexpected exception was swallowed"
            assertAutocommit connection
        , testCase "cancellation during authorization releases the transaction" . withReadDatabase $ \path connection bearer -> do
            entered <- newEmptyMVar
            blocked <- newEmptyMVar @()
            finished <- newEmptyMVar
            let clock = putMVar entered () >> takeMVar blocked >> pure instant

            bracket (forkFinally (listWithClock clock connection bearer) (putMVar finished)) killThread $ \worker -> do
                await (takeMVar entered)
                killThread worker

                result <- await (takeMVar finished)
                case result of
                    Left exception -> fromException exception @?= Just ThreadKilled
                    Right _ -> assertFailure "cancellation was swallowed"

            assertAutocommit connection
            requireRight =<< withExistingFile path (`SQL.execute_` "UPDATE article SET revision = revision + 1")
        , testCase "COMMIT Busy rolls back a controlled clock-side write" . withReadDatabase $ \path connection bearer -> do
            requireRight
                =<< withExistingFile
                    path
                    ( \reader -> bracket_ (SQL.execute_ reader "BEGIN") (SQL.execute_ reader "ROLLBACK") $ do
                        void (SQL.query_ reader "SELECT id FROM article" :: IO [Only ByteString.ByteString])
                        let clock = SQL.execute_ connection "UPDATE article SET revision = 42" >> pure instant

                        await (listWithClock clock connection bearer) >>= assertLeft StoreBusy
                        assertAutocommit connection
                    )
            readAt connection bearer articleIdentifier >>= assertSame (Right (Just articleFixture))
        , testCase "a malformed article fails the read after its transaction has been committed" . withReadDatabase $ \_ connection bearer -> do
            SQL.execute connection "UPDATE article SET url = 'invalid' WHERE id = ?" . Only =<< requireRight (toArticleBytes articleIdentifier)
            -- Only a commit keeps this write, because a failure inside the transaction rolls it back.
            let clock = SQL.execute_ connection "UPDATE article SET revision = 42" >> pure instant
            forM_ [void <$> listWithClock clock connection bearer, void <$> readWithClock clock connection bearer articleIdentifier] $ \readMalformed -> do
                SQL.execute_ connection "UPDATE article SET revision = 0"
                readMalformed >>= assertLeft StoreCorrupt
                SQL.query_ connection "SELECT DISTINCT revision FROM article" >>= (@?= [Only (42 :: Int)])
                assertAutocommit connection
        , testCase "SQLite automatic rollback preserves the original fault" . withReadDatabase $ \_ connection bearer -> do
            let clock = do
                    SQL.execute_ connection "UPDATE article SET revision = 42"
                    SQL.execute_ connection "INSERT OR ROLLBACK INTO article SELECT * FROM article"
                    pure instant

            listWithClock clock connection bearer >>= assertLeft StoreFault
            assertAutocommit connection
            readAt connection bearer articleIdentifier >>= assertSame (Right (Just articleFixture))
        , testCase "a read finishes before a waiting revocation commits; the next read is denied" . withReadDatabase $ \path connection _ -> do
            insertGrant connection collection readChild
            bearer <- requireRight (parseBearer zeroToken)
            entered <- newEmptyMVar
            resume <- newEmptyMVar
            finished <- newEmptyMVar
            let clock = putMVar entered () >> takeMVar resume >> pure instant

            bracket (forkFinally (readWithClock clock connection bearer articleIdentifier) (putMVar finished)) killThread $ \_ -> do
                await (takeMVar entered)
                requireRight
                    =<< withExistingFile
                        path
                        ( \writer -> do
                            SQL.execute_ writer "BEGIN IMMEDIATE"
                            SQL.execute_ writer "UPDATE article SET revision = 42"
                            SQL.execute writer "DELETE FROM capability WHERE id = ?" . Only =<< requireRight (toCapabilityBytes childIdentifier)

                            commit <- try @SQL.SQLError (SQL.execute_ writer "COMMIT")
                            case commit of
                                Left err -> SQL.sqlError err @?= SQLite.ErrorBusy
                                Right () -> assertFailure "writer committed while the read transaction was active"

                            putMVar resume ()
                            result <- await (takeMVar finished)
                            case result of
                                Left exception -> throwIO exception
                                Right articles -> assertSame (Right (Just articleFixture)) articles
                            SQL.execute_ writer "COMMIT"
                        )

            readAt connection bearer articleIdentifier >>= assertLeft StoreDenied
            owner <- requireRight (parseBearer goldenToken)
            readAt connection owner articleIdentifier >>= assertSame (Right (Just articleFixture{storedRevision = 42}))
            assertAutocommit connection
        ]

------------------------------------------------------------------------
-- Fixtures and database checks
------------------------------------------------------------------------

instant, deadline :: UTCTime
instant = fromTimestamp 1000000
deadline = fromTimestamp 2000000

readChild :: StoredGrant
readChild = childFixture{storedGrant = (storedGrant childFixture){grantExpiresAt = Just deadline}, storedTokenHash = zeroDigest}

secondArticle :: StoredArticle
secondArticle = articleFixture{storedArticle = (storedArticle articleFixture){articleId = identifier, articleUrl = secondUrl, articleTags = tags}, storedRevision = 7}
  where
    -- One tag is also on the first article.
    tags = either (error . show) id (parseTags "haskell, security")
    identifier = either (error . show) id (parseArticleId "123e4567-e89b-42d3-a456-426614174008")

withReadDatabase :: (FilePath -> Connection -> Bearer -> IO a) -> IO a
withReadDatabase use = withEmptyDatabase $ \path _ connection -> do
    requireRight =<< initializeSchema connection collection
    insertGrant connection collection rootFixture{storedTokenHash = goldenDigest}
    insertArticle connection articleFixture
    insertArticle connection secondArticle
    bearer <- requireRight (parseBearer goldenToken)
    use path connection bearer

readAt :: Connection -> Bearer -> ArticleId -> IO (Either StoreError (Maybe StoredArticle))
readAt = readWithClock (pure instant)

readWithClock :: IO UTCTime -> Connection -> Bearer -> ArticleId -> IO (Either StoreError (Maybe StoredArticle))
readWithClock clock connection bearer = readArticle connection bearer clock

listAt :: Connection -> Bearer -> IO (Either StoreError [StoredArticle])
listAt = listWithClock (pure instant)

-- | The first page of all articles, which contains both fixtures.
listWithClock :: IO UTCTime -> Connection -> Bearer -> IO (Either StoreError [StoredArticle])
listWithClock clock connection bearer = fmap listingArticles <$> listArticles connection bearer clock (unlimited Everything 1) Nothing

chainId :: Int -> CapabilityId
chainId depth = either (error . show) id . parseCapabilityId $ "123e4567-e89b-42d3-a456-42661417401" <> Text.pack (show depth)

installChain :: Connection -> IO ()
installChain connection = forM_ [1 .. 4] $ \depth -> do
    let parent = if depth == 1 then rootIdentifier else chainId (depth - 1)
        grant = GrantSnapshot (chainId depth) (Just parent) (WholeCollection collection) (Set.fromList [ReadArticles, Delegate]) (Just deadline) depth
        digest = if depth == 4 then zeroDigest else ByteString.replicate 32 (fromIntegral depth)
    insertGrant connection collection (StoredGrant grant digest Nothing)

chainCorruptions :: [SQL.Query]
chainCorruptions =
    [ "DELETE FROM capability WHERE depth = 0"
    , "DELETE FROM capability WHERE depth = 1"
    , "DELETE FROM capability WHERE depth = 2"
    , "DELETE FROM capability WHERE depth = 3"
    , "UPDATE capability SET parent_id = (SELECT id FROM capability WHERE depth = 4) WHERE depth = 2"
    , "UPDATE capability SET depth = 1 WHERE depth = 2"
    , "DELETE FROM capability_permission WHERE permission = 'delegate' AND capability_id = (SELECT id FROM capability WHERE depth = 2)"
    , "DELETE FROM capability_permission WHERE permission = 'read' AND capability_id = (SELECT id FROM capability WHERE depth = 2)"
    , "UPDATE capability SET expires_at = 1000000 WHERE depth = 2"
    , "UPDATE capability SET expires_at = 1500000 WHERE depth = 2"
    , "UPDATE capability SET expires_at = 1000000 WHERE depth = 4"
    , "UPDATE capability SET scope_article_id = (SELECT id FROM article LIMIT 1) WHERE depth = 2"
    ]

loosenArticles :: Connection -> IO ()
loosenArticles connection = do
    SQL.execute_ connection "PRAGMA foreign_keys = OFF"
    SQL.execute_ connection "CREATE TABLE copy AS SELECT * FROM article"
    SQL.execute_ connection "DROP TABLE article"
    SQL.execute_ connection "CREATE TABLE article AS SELECT * FROM copy"
    SQL.execute_ connection "PRAGMA foreign_keys = ON"

-- | A URL distinct from the first article's, because a collection stores each URL once.
secondUrl :: WebUrl
secondUrl = either (error . show) id (parseWebUrl "https://example.com/second")
