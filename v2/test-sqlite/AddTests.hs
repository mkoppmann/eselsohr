{- |
Module      : AddTests
Description : Protected article addition and deletion tests

'addTests' checks that adding requires AddArticles on the whole collection inside the write transaction, inserts an unread article at revision zero created at the authorization instant in whole microseconds, and stores at most one article per URL.
Only a grant with ReadArticles may learn that a URL was already stored; every other grant must receive the same result for a new and a stored URL, and both must be written to the file.
Failure cases cover a one-article grant, a primary-key collision from a fixed generator, and rollback after an exception and after cancellation.

'quotaTests' checks that a full collection gives every grant with AddArticles the same result for a new and a stored URL and writes nothing, that it accepts additions again after a deletion, and that a grant without AddArticles is denied before the articles are counted.
Two connections compete for the last free place.

'previewTests' checks that a preview returns what the addition after it returns, for every grant with AddArticles, that it writes nothing, and that it is denied like the addition.
A trace of the statements shows when a preview looks for the URL, which would take time that reveals a stored one.

'deletionTests' checks that deleting requires only DeleteArticles on the article, removes the grants scoped to it with their descendants and no others, and has the same result for a missing article.
Failure cases cover expiry, revocation, and rollback after an exception, a cancellation, and a blocked commit.
-}
module AddTests (addTests, quotaTests, previewTests, deletionTests) where

import BearerTests (goldenDigest, goldenToken, zeroDigest, zeroToken)
import Control.Concurrent (forkFinally, killThread, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (AsyncException (..), ErrorCall (..), bracket, fromException, throwIO, try)
import Control.Monad (filterM, forM, forM_, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), picosecondsToDiffTime)
import Database.SQLite.Simple (Connection (..), Only (..))
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3.Direct qualified as Direct
import Eselsohr.Article (Article (..), ArticleState (..), Title, mkTitle, noTags, setReadState)
import Eselsohr.Capability
import Eselsohr.Id (ArticleId, CapabilityId, parseArticleId, parseCapabilityId)
import Eselsohr.Store (AddResult (..))
import Eselsohr.Store.SQLite.Articles
import Eselsohr.Store.SQLite.Bearer (Bearer, parseBearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Open (withExistingFile)
import Eselsohr.Store.SQLite.Schema (initializeSchema)
import Eselsohr.WebUrl (WebUrl, parseWebUrl, renderWebUrl)
import Numeric.Natural (Natural)
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

addTests :: TestTree
addTests =
    testGroup
        "Protected addition"
        [ testCase "the owner adds an unread article at revision zero" . withAddDatabase $ \connection owner -> do
            addArticle connection owner (pure instant) quota (pure newIdentifier) newUrl newTitle >>= (@?= Right Accepted)
            stored <- storedArticles connection
            assertSame [StoredArticle (Article newIdentifier newTitle newUrl noTags Unread instant) 0] stored
        , testCase "an addition stores the folded title, and a stored URL keeps both titles" . withAddDatabase $ \connection owner -> do
            title <- requireRight (mkTitle "Über Straßen")
            other <- requireRight (parseArticleId "123e4567-e89b-42d3-a456-426614174011")
            forM_ [(newIdentifier, title, Accepted), (other, newTitle, AlreadyStored)] $ \(identifier, submitted, result) -> do
                addArticle connection owner (pure instant) quota (pure identifier) newUrl submitted >>= (@?= Right result)
                SQL.query_ connection "SELECT title, title_folded FROM article" >>= (@?= [("Über Straßen" :: Text, "über strassen" :: Text)])
        , testCase "the creation time is the authorization instant in whole microseconds" . withAddDatabase $ \connection owner -> do
            let precise = UTCTime (utctDay instant) (picosecondsToDiffTime 1234567891)
            addArticle connection owner (pure precise) quota (pure newIdentifier) newUrl newTitle >>= (@?= Right Accepted)
            stored <- storedArticles connection
            map (articleCreatedAt . storedArticle) stored @?= [UTCTime (utctDay instant) (picosecondsToDiffTime 1234000000)]
        , testCase "an add-only contributor may add, a one-article grant may not" . withAddDatabase $ \connection _ -> do
            insertArticle connection articleFixture
            insertGrant connection collection (contributor (WholeCollection collection))
            child <- bearerFor zeroToken
            addArticle connection child (pure instant) quota (pure newIdentifier) newUrl newTitle >>= (@?= Right Accepted)

            removeHolder connection
            insertGrant connection collection (contributor (OneArticle collection articleIdentifier))
            other <- requireRight (parseArticleId "123e4567-e89b-42d3-a456-426614174011")
            otherUrl <- requireRight (parseWebUrl "https://example.com/other")
            addArticle connection child (pure instant) quota (pure other) otherUrl newTitle >>= (@?= Left StoreDenied)
            identifiers <- map (articleId . storedArticle) <$> storedArticles connection
            identifiers @?= [articleIdentifier, newIdentifier]
        , testCase "a stored URL with another title leaves one unchanged article" . withAddDatabase $ \connection owner -> do
            insertArticle connection articleFixture{storedArticle = setReadState Read (storedArticle articleFixture), storedRevision = 4}
            before <- storedArticles connection
            addArticle connection owner (pure instant) quota (pure newIdentifier) storedUrl newTitle >>= (@?= Right AlreadyStored)
            storedArticles connection >>= assertSame before
            assertAutocommit connection
        , withAndWithoutTags "a grant with ReadArticles learns that its URL was already stored" $ checkAdditions AlreadyStored . ([AddArticles, ReadArticles] <>)
        , withAndWithoutTags "any other grant gets the same result for a new and a stored URL" $ checkAdditions Accepted . ([AddArticles] <>)
        , testCase "a URL that is stored while the addition waits for the write lock counts as stored" . withDeletionDatabase $ \path connection owner -> do
            SQL.execute_ connection "DELETE FROM article"
            SQL.withConnection path $ \writer -> do
                SQL.execute_ writer "BEGIN IMMEDIATE"
                insertArticle writer otherArticle
                blockedUntil (commitWhileWaiting writer) (addArticle connection owner (pure instant) quota (pure missingIdentifier) newUrl newTitle) >>= (@?= Right AlreadyStored)
            storedArticles connection >>= assertSame [otherArticle]
        , testCase "a stored URL is written to the file like a new one" . withDeletionDatabase $ \path connection _ -> do
            holder <- installHolder connection [AddArticles] (WholeCollection collection)
            SQL.withConnection path $ \observer ->
                forM_ [storedUrl, freshUrl] $ \url -> do
                    before <- dataVersion observer
                    addArticle connection holder (pure instant) quota (pure missingIdentifier) url newTitle >>= (@?= Right Accepted)
                    after <- dataVersion observer
                    assertBool ("nothing was written for " <> show (renderWebUrl url)) (after /= before)
        , testCase "a primary-key collision is a fault and changes nothing" . withAddDatabase $ \connection owner -> do
            insertArticle connection articleFixture
            before <- storedArticles connection
            addArticle connection owner (pure instant) quota (pure articleIdentifier) newUrl newTitle >>= (@?= Left StoreFault)
            storedArticles connection >>= assertSame before
            assertAutocommit connection
        , testCase "authorization and the generator run inside the write transaction" . withAddDatabase $ \connection owner -> do
            samples <- newIORef ([] :: [(Text, Bool)])
            let inside label = do
                    autocommit <- Direct.getAutoCommit (connectionHandle connection)
                    modifyIORef' samples ((label, autocommit) :)
                clock = inside "clock" >> pure instant
                generate = inside "generator" >> pure newIdentifier
            addArticle connection owner clock quota generate newUrl newTitle >>= (@?= Right Accepted)
            readIORef samples >>= (@?= [("generator", False), ("clock", False)])
        , testCase "an exception from the generator rolls the addition back" . withAddDatabase $ \connection owner -> do
            result <- try @ErrorCall (addArticle connection owner (pure instant) quota (throwIO (ErrorCall "generator failed")) newUrl newTitle)
            either (const (pure ())) (const (assertFailure "the exception was not propagated")) result
            storedArticles connection >>= assertSame []
            assertAutocommit connection
        , testCase "cancellation inside the transaction rolls the addition back" . withAddDatabase $ \connection owner -> do
            entered <- newEmptyMVar
            release <- newEmptyMVar
            finished <- newEmptyMVar
            let generate = putMVar entered () >> takeMVar release >> pure newIdentifier
            worker <- forkFinally (addArticle connection owner (pure instant) quota generate newUrl newTitle) (putMVar finished)

            await (takeMVar entered)
            killThread worker
            outcome <- await (takeMVar finished)
            putMVar release ()

            either (const (pure ())) (const (assertFailure "the addition was not cancelled")) outcome
            storedArticles connection >>= assertSame []
            assertAutocommit connection
        ]
  where
    -- All grants use one database, and each starts with a single commit, because every commit waits for the disk.
    checkAdditions known required = withAddDatabase $ \connection _ -> forM_ otherPermissionSets $ \others -> do
        let permissions = required <> others
        holder <- SQL.withTransaction connection $ do
            SQL.execute_ connection "DELETE FROM article"
            SQL.execute_ connection "DELETE FROM capability WHERE depth = 1"
            insertArticle connection articleFixture
            installHolder connection permissions (WholeCollection collection)
        let add = addArticle connection holder (pure instant) quota

        fresh <- add (pure newIdentifier) newUrl newTitle
        repeated <- add (pure missingIdentifier) newUrl newTitle
        stored <- add (pure missingIdentifier) storedUrl newTitle

        (permissions, [fresh, repeated, stored]) @?= (permissions, map Right [Accepted, known, known])
        identifiers <- map (articleId . storedArticle) <$> storedArticles connection
        identifiers @?= [articleIdentifier, newIdentifier]
    contributor scope =
        StoredGrant
            { storedGrant = GrantSnapshot childIdentifier (Just rootIdentifier) scope (Set.singleton AddArticles) (Just deadline) 1
            , storedTokenHash = zeroDigest
            , storedPetname = Nothing
            }

------------------------------------------------------------------------
-- Quota
------------------------------------------------------------------------

quotaTests :: TestTree
quotaTests =
    testGroup
        "Collection quota"
        [ testCase "a collection accepts additions until it stores as many articles as the quota" $
            forM_ [(1, CollectionFull), (2, CollectionFull), (3, Accepted), (2 ^ (64 :: Int), Accepted)] $ \(limit, expected) ->
                withDeletionDatabase $ \_ connection owner -> do
                    result <- addArticle connection owner (pure instant) limit (pure missingIdentifier) freshUrl newTitle
                    (limit, result) @?= (limit, Right expected)
                    count <- length <$> storedArticles connection
                    count @?= if expected == Accepted then 3 else 2
        , testCase "a full collection treats a new and a stored URL alike and writes neither" $
            forM_ [[AddArticles], [AddArticles, ReadArticles], [minBound .. maxBound]] $ \permissions -> withDeletionDatabase $ \path connection _ -> do
                holder <- installHolder connection permissions (WholeCollection collection)
                SQL.withConnection path $ \observer -> do
                    before <- dataVersion observer
                    forM_ [freshUrl, storedUrl] $ \url -> do
                        result <- addArticle connection holder (pure instant) 2 (assertFailure "an identifier was generated") url newTitle
                        (permissions, result) @?= (permissions, Right CollectionFull)
                    dataVersion observer >>= (@?= before)
                storedArticles connection >>= assertSame [articleFixture, otherArticle]
                assertAutocommit connection
        , testCase "a deletion makes room for one article" . withDeletionDatabase $ \_ connection owner -> do
            let add = addArticle connection owner (pure instant) 2
            deleteArticle connection owner (pure instant) articleIdentifier >>= (@?= Right ())
            add (pure missingIdentifier) freshUrl newTitle >>= (@?= Right Accepted)
            add (pure articleIdentifier) storedUrl newTitle >>= (@?= Right CollectionFull)
        , testCase "a grant that may not add is denied before the articles are counted" . withDeletionDatabase $ \_ connection _ -> do
            holder <- installHolder connection (filter (/= AddArticles) [minBound .. maxBound]) (WholeCollection collection)
            SQL.execute_ connection "ALTER TABLE article RENAME TO hidden"
            addArticle connection holder (pure instant) 2 (pure missingIdentifier) freshUrl newTitle >>= (@?= Left StoreDenied)
        , testCase "only one of two connections gets the last free place" . withDeletionDatabase $ \path connection owner -> do
            entered <- newEmptyMVar
            release <- newEmptyMVar
            finished <- newEmptyMVar
            let generate = putMVar entered () >> takeMVar release >> pure missingIdentifier
                first = addArticle connection owner (pure instant) 3 generate freshUrl newTitle

            bracket (forkFinally first (putMVar finished)) killThread $ \_ -> do
                await (takeMVar entered)
                second <- withExistingFile path $ \other ->
                    blockedUntil (putMVar release ()) (addArticle other owner (pure instant) 3 (assertFailure "an identifier was generated") lastUrl newTitle)
                requireRight second >>= (@?= Right CollectionFull)
                await (takeMVar finished) >>= either throwIO (@?= Right Accepted)
            urls <- map (articleUrl . storedArticle) <$> storedArticles connection
            assertSame [storedUrl, newUrl, freshUrl] urls
        ]

------------------------------------------------------------------------
-- Preview
------------------------------------------------------------------------

previewTests :: TestTree
previewTests =
    testGroup
        "Preview of an addition"
        [ withAndWithoutTags "a preview for a grant with ReadArticles returns what the addition after it returns" $ checkPreviews AlreadyStored . ([AddArticles, ReadArticles] <>)
        , withAndWithoutTags "a preview for any other grant returns what the addition after it returns" $ checkPreviews Accepted . ([AddArticles] <>)
        , testCase "a preview writes nothing" . withDeletionDatabase $ \path connection owner ->
            SQL.withConnection path $ \observer -> do
                before <- dataVersion observer
                forM_ [(limit, url) | limit <- [2, 3], url <- [freshUrl, storedUrl]] $ \(limit, url) ->
                    previewAddition connection owner (pure instant) limit url >>= requireRight
                dataVersion observer >>= (@?= before)
                storedArticles connection >>= assertSame [articleFixture, otherArticle]
                assertAutocommit connection
        , testCase "a preview doesn’t wait for another connection that writes" . withDeletionDatabase $ \path connection owner ->
            SQL.withConnection path $ \writer -> do
                SQL.execute_ writer "BEGIN IMMEDIATE"
                previewAddition connection owner (pure instant) 3 freshUrl >>= (@?= Right Accepted)
                SQL.execute_ writer "ROLLBACK"
        , testCase "a bearer that may not add is denied before the articles are counted" . withDeletionDatabase $ \_ connection _ -> do
            contributor <- installHolder connection [AddArticles] (WholeCollection collection)
            previewAddition connection contributor (pure instant) 2 freshUrl >>= (@?= Right CollectionFull)

            SQL.execute_ connection "ALTER TABLE article RENAME TO hidden"
            previewAddition connection contributor (pure deadline) 2 freshUrl >>= (@?= Left StoreDenied)
            removeHolder connection
            previewAddition connection contributor (pure instant) 2 freshUrl >>= (@?= Left StoreDenied)
            forM_ [(filter (/= AddArticles) [minBound .. maxBound], WholeCollection collection), ([minBound .. maxBound], OneArticle collection articleIdentifier)] $ \(permissions, scope) -> do
                holder <- installHolder connection permissions scope
                previewAddition connection holder (pure instant) 2 freshUrl >>= (@?= Left StoreDenied)
                removeHolder connection
        , testCase "a preview looks for the URL only for a grant with ReadArticles and only if there is a free place" . withDeletionDatabase $ \_ connection owner -> do
            contributor <- installHolder connection (filter (/= ReadArticles) [minBound .. maxBound]) (WholeCollection collection)
            let statements holder limit url = do
                    recorded <- newIORef []
                    SQL.setTrace connection (Just (\statement -> modifyIORef' recorded (statement :)))
                    _ <- previewAddition connection holder (pure instant) limit url >>= requireRight
                    SQL.setTrace connection Nothing
                    readIORef recorded

            fresh <- statements contributor 3 freshUrl
            statements contributor 3 storedUrl >>= (@?= fresh)
            assertBool "the articles were not counted" (any (Text.isInfixOf "count(*)") fresh)

            -- The trace contains the values of the parameters.
            forM_ [(2, False), (3, True)] $ \(limit, expected) -> forM_ [freshUrl, storedUrl] $ \url -> do
                asked <- any (Text.isInfixOf (renderWebUrl url)) <$> statements owner limit url
                (limit, asked) @?= (limit, expected)
        ]
  where
    checkPreviews known required = withDeletionDatabase $ \_ connection _ -> forM_ otherPermissionSets $ \others -> do
        holder <- SQL.withTransaction connection $ do
            SQL.execute connection "DELETE FROM article WHERE url = ?" (Only (renderWebUrl freshUrl))
            removeHolder connection
            installHolder connection (required <> others) (WholeCollection collection)

        results <- forM [(2, freshUrl), (2, storedUrl), (3, storedUrl), (3, freshUrl)] $ \(limit, url) -> do
            previewed <- previewAddition connection holder (pure instant) limit url
            added <- addArticle connection holder (pure instant) limit (pure missingIdentifier) url newTitle
            pure (previewed, added)

        (others, results) @?= (others, [(Right result, Right result) | result <- [CollectionFull, CollectionFull, known, Accepted]])

------------------------------------------------------------------------
-- Deletion
------------------------------------------------------------------------

deletionTests :: TestTree
deletionTests =
    testGroup
        "Protected deletion"
        [ testCase "the owner deletes an article whatever its revision and contents are" $
            forM_ ["revision = 0", "revision = 9223372036854775807, state = 'read'", "title = ' malformed '"] $ \assignment ->
                withDeletionDatabase $ \_ connection owner -> do
                    SQL.execute connection ("UPDATE article SET " <> assignment <> " WHERE id = ?") . Only =<< requireRight (toArticleBytes articleIdentifier)
                    deleteArticle connection owner (pure instant) articleIdentifier >>= (@?= Right ())
                    storedArticles connection >>= assertSame [otherArticle]
                    storedGrants connection >>= (@?= [rootIdentifier])
                    assertAutocommit connection
        , testCase "DeleteArticles alone permits a deletion, and no other permission does" $
            forM_ [[], [DeleteArticles], [minBound .. maxBound], filter (/= DeleteArticles) [minBound .. maxBound]] $ \permissions ->
                withDeletionDatabase $ \_ connection _ -> do
                    holder <- installHolder connection permissions (WholeCollection collection)
                    result <- deleteArticle connection holder (pure instant) articleIdentifier
                    remaining <- storedArticles connection
                    let allowed = DeleteArticles `elem` permissions
                    result @?= if allowed then Right () else Left StoreDenied
                    assertSame (if allowed then [otherArticle] else [articleFixture, otherArticle]) remaining
        , testCase "a one-article grant deletes its article and then no longer exists" . withDeletionDatabase $ \_ connection _ -> do
            holder <- installHolder connection [DeleteArticles] (OneArticle collection articleIdentifier)
            forM_ [newIdentifier, missingIdentifier] $ deleteArticle connection holder (pure instant) >=> (@?= Left StoreDenied)
            storedArticles connection >>= assertSame [articleFixture, otherArticle]

            deleteArticle connection holder (pure instant) articleIdentifier >>= (@?= Right ())
            storedArticles connection >>= assertSame [otherArticle]
            storedGrants connection >>= (@?= [rootIdentifier])
            deleteArticle connection holder (pure instant) articleIdentifier >>= (@?= Left StoreDenied)
        , testCase "only the grants scoped to the article and their descendants go with it" . withDeletionDatabase $ \_ connection owner -> do
            installTree connection
            storedGrants connection >>= (@?= [rootIdentifier, wholeGrant, scopedGrant, scopedChild, otherGrant])

            deleteArticle connection owner (pure instant) articleIdentifier >>= (@?= Right ())
            storedGrants connection >>= (@?= [rootIdentifier, wholeGrant, otherGrant])
            SQL.query_ connection "SELECT count(*) FROM capability_permission WHERE capability_id NOT IN (SELECT id FROM capability)" >>= (@?= [Only (0 :: Int64)])
        , testCase "a missing article gives the same result and changes nothing" . withDeletionDatabase $ \_ connection owner -> do
            installTree connection
            before <- SQL.query_ connection "SELECT total_changes()" :: IO [Only Int64]
            deleteArticle connection owner (pure instant) missingIdentifier >>= (@?= Right ())
            SQL.query_ connection "SELECT total_changes()" >>= (@?= before)
            storedArticles connection >>= assertSame [articleFixture, otherArticle]
        , testCase "a denial precedes any access to articles" . withDeletionDatabase $ \_ connection _ -> do
            holder <- installHolder connection [ReadArticles] (WholeCollection collection)
            SQL.execute_ connection "PRAGMA foreign_keys = OFF"
            SQL.execute_ connection "DROP TABLE article"
            SQL.execute_ connection "PRAGMA foreign_keys = ON"
            deleteArticle connection holder (pure instant) articleIdentifier >>= (@?= Left StoreDenied)
        , testCase "expired and revoked bearers are denied" . withDeletionDatabase $ \_ connection _ -> do
            holder <- installHolder connection [DeleteArticles] (WholeCollection collection)
            deleteArticle connection holder (pure deadline) articleIdentifier >>= (@?= Left StoreDenied)
            removeHolder connection
            deleteArticle connection holder (pure instant) articleIdentifier >>= (@?= Left StoreDenied)
            storedArticles connection >>= assertSame [articleFixture, otherArticle]
        , testCase "a grant that expires while its deletion waits for the write lock is denied" . withDeletionDatabase $ \path connection _ -> do
            holder <- installHolder connection [DeleteArticles] (WholeCollection collection)
            now <- newIORef instant
            SQL.withConnection path $ \writer -> do
                SQL.execute_ writer "BEGIN IMMEDIATE"
                let release = writeIORef now deadline >> SQL.execute_ writer "ROLLBACK"
                blockedUntil release (deleteArticle connection holder (readIORef now) articleIdentifier) >>= (@?= Left StoreDenied)
            storedArticles connection >>= assertSame [articleFixture, otherArticle]
        , testCase "a grant that is revoked while its deletion waits for the write lock is denied" . withDeletionDatabase $ \path connection _ -> do
            holder <- installHolder connection [DeleteArticles] (WholeCollection collection)
            SQL.withConnection path $ \writer -> do
                SQL.execute_ writer "PRAGMA foreign_keys = ON"
                SQL.execute_ writer "BEGIN IMMEDIATE"
                SQL.execute writer "DELETE FROM capability WHERE token_hash = ?" (Only zeroDigest)
                blockedUntil (commitWhileWaiting writer) (deleteArticle connection holder (pure instant) articleIdentifier) >>= (@?= Left StoreDenied)
            storedArticles connection >>= assertSame [articleFixture, otherArticle]
        , testCase "a checked request keeps its article after another check" . withDeletionDatabase $ \_ connection owner -> do
            result <- runWriteTransaction connection owner (pure instant) $ do
                request <- checkDeletion articleIdentifier
                _ <- checkDeletion newIdentifier
                removeArticle request >> removeArticle request
            result @?= Right ()
            storedArticles connection >>= assertSame [otherArticle]
        , testCase "an exception after the deletion restores the article and its grants" . withDeletionDatabase $ \_ connection owner -> do
            installTree connection
            clock <- failingOnSecondUse instant (throwIO CallbackFailure)
            result <- try @CallbackFailure (deleteBoth connection owner clock)
            result @?= Left CallbackFailure
            assertNothingDeleted connection
        , testCase "cancellation after the deletion restores the article and its grants" . withDeletionDatabase $ \_ connection owner -> do
            installTree connection
            entered <- newEmptyMVar
            blocked <- newEmptyMVar
            finished <- newEmptyMVar
            clock <- failingOnSecondUse instant (putMVar entered () >> takeMVar blocked)

            bracket (forkFinally (deleteBoth connection owner clock) (putMVar finished)) killThread $ \worker -> do
                await (takeMVar entered)
                killThread worker
                outcome <- await (takeMVar finished)
                either ((@?= Just ThreadKilled) . fromException) (const (assertFailure "the deletion was not cancelled")) outcome
            assertNothingDeleted connection
        , testCase "a commit that lasting reads block restores the article and its grants" . withDeletionDatabase $ \path connection owner -> do
            installTree connection
            SQL.withConnection path $ \reader -> do
                SQL.execute_ reader "BEGIN DEFERRED"
                storedArticles reader >>= assertSame [articleFixture, otherArticle]
                await (deleteArticle connection owner (pure instant) articleIdentifier) >>= (@?= Left StoreBusy)
                await (deleteArticle connection owner (pure instant) missingIdentifier) >>= (@?= Left StoreBusy)
                SQL.execute_ reader "ROLLBACK"
            assertNothingDeleted connection
        ]
  where
    deleteBoth connection owner clock =
        runWriteTransaction connection owner clock $ do
            checkDeletion articleIdentifier >>= removeArticle
            checkDeletion newIdentifier >>= removeArticle
    assertNothingDeleted connection = do
        storedArticles connection >>= assertSame [articleFixture, otherArticle]
        storedGrants connection >>= (@?= [rootIdentifier, wholeGrant, scopedGrant, scopedChild, otherGrant])
        assertAutocommit connection

------------------------------------------------------------------------
-- Fixtures and database checks
------------------------------------------------------------------------

newIdentifier, missingIdentifier :: ArticleId
missingIdentifier = either (error . show) id (parseArticleId "123e4567-e89b-42d3-a456-426614174099")
newIdentifier = either (error . show) id (parseArticleId "123e4567-e89b-42d3-a456-426614174010")

newUrl, storedUrl, freshUrl, lastUrl :: WebUrl
newUrl = either (error . show) id (parseWebUrl "https://example.com/new")
freshUrl = either (error . show) id (parseWebUrl "https://example.com/fresh")
lastUrl = either (error . show) id (parseWebUrl "https://example.com/last")
storedUrl = articleUrl (storedArticle articleFixture)

newTitle :: Title
newTitle = either (error . show) id (mkTitle "A new article")

-- | A second article that is read and has another revision, with the identifier and URL that additions use.
otherArticle :: StoredArticle
otherArticle = articleFixture{storedArticle = setReadState Read (storedArticle articleFixture){articleId = newIdentifier, articleUrl = newUrl}, storedRevision = 7}

wholeGrant, scopedGrant, scopedChild, otherGrant :: CapabilityId
wholeGrant = either (error . show) id (parseCapabilityId "123e4567-e89b-42d3-a456-426614174021")
scopedGrant = either (error . show) id (parseCapabilityId "123e4567-e89b-42d3-a456-426614174022")
scopedChild = either (error . show) id (parseCapabilityId "123e4567-e89b-42d3-a456-426614174023")
otherGrant = either (error . show) id (parseCapabilityId "123e4567-e89b-42d3-a456-426614174024")

-- | Every set of the permissions that decide neither about an addition nor about its result, without ChangeTags.
otherPermissionSets :: [[Permission]]
otherPermissionSets = filterM (const [False, True]) (filter (`notElem` [AddArticles, ReadArticles, ChangeTags]) [minBound .. maxBound])

-- | A test for the 'otherPermissionSets' and one for the same sets with ChangeTags, because one for all of them can take too long on a slow disk.
withAndWithoutTags :: String -> ([Permission] -> Assertion) -> TestTree
withAndWithoutTags name check = testGroup name [testCase "without ChangeTags" (check []), testCase "with ChangeTags" (check [ChangeTags])]

-- | A quota that none of the tests reaches.
quota :: Natural
quota = 5000

instant, deadline :: UTCTime
instant = fromTimestamp 1000000
deadline = fromTimestamp 2000000

withAddDatabase :: (Connection -> Bearer -> IO a) -> IO a
withAddDatabase use = withEmptyDatabase $ \_ _ connection -> do
    requireRight =<< initializeSchema connection collection
    insertGrant connection collection rootFixture{storedTokenHash = goldenDigest}
    owner <- bearerFor goldenToken
    use connection owner

withDeletionDatabase :: (FilePath -> Connection -> Bearer -> IO a) -> IO a
withDeletionDatabase use = withEmptyDatabase $ \path _ connection -> do
    requireRight =<< initializeSchema connection collection
    insertGrant connection collection rootFixture{storedTokenHash = goldenDigest}
    mapM_ (insertArticle connection) [articleFixture, otherArticle]
    bearerFor goldenToken >>= use path connection

-- | Install a child of the root for 'zeroToken'.
installHolder :: Connection -> [Permission] -> Scope -> IO Bearer
installHolder connection permissions scope = do
    insertGrant connection collection (StoredGrant (GrantSnapshot childIdentifier (Just rootIdentifier) scope (Set.fromList permissions) (Just deadline) 1) zeroDigest Nothing)
    bearerFor zeroToken

-- | Revoke the grant of 'installHolder'.
removeHolder :: Connection -> IO ()
removeHolder connection = SQL.execute connection "DELETE FROM capability WHERE token_hash = ?" (Only zeroDigest)

-- | Install a grant for the whole collection, one below it for the first article with a child, and one beside them for the other article.
installTree :: Connection -> IO ()
installTree connection =
    forM_ (zip [1 ..] tree) $ \(seed, (identifier, parent, scope, depth)) ->
        insertGrant connection collection (StoredGrant (GrantSnapshot identifier (Just parent) scope (Set.fromList [DeleteArticles, Delegate]) (Just deadline) depth) (ByteString.replicate 32 seed) Nothing)
  where
    tree =
        [ (wholeGrant, rootIdentifier, WholeCollection collection, 1)
        , (scopedGrant, wholeGrant, OneArticle collection articleIdentifier, 2)
        , (scopedChild, scopedGrant, OneArticle collection articleIdentifier, 3)
        , (otherGrant, wholeGrant, OneArticle collection newIdentifier, 2)
        ]

storedGrants :: Connection -> IO [CapabilityId]
storedGrants connection = do
    rows <- SQL.query_ connection "SELECT id FROM capability ORDER BY id" :: IO [Only ByteString]
    traverse (\(Only bytes) -> requireRight (fromCapabilityBytes bytes)) rows

bearerFor :: Text -> IO Bearer
bearerFor = requireRight . parseBearer

-- | A value that SQLite changes when another connection has written to the file.
dataVersion :: Connection -> IO [Only Int64]
dataVersion connection = SQL.query_ connection "PRAGMA data_version"

storedArticles :: Connection -> IO [StoredArticle]
storedArticles connection = do
    rows <- SQL.query_ connection (selectArticles <> " ORDER BY id")
    traverse (requireRight . fromArticleRow) rows
