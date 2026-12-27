{- |
Module      : AddTests
Description : Protected article addition and deletion tests

Where one test covers many sets of permissions, a single database serves all of them, because every commit waits for the disk.
-}
module AddTests (addTests, quotaTests, limitTests, previewTests, deletionTests) where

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
import Eselsohr.Store.SQLite.Bearer (Bearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Holder (Holder (..))
import Eselsohr.WebUrl (WebUrl, parseWebUrl, renderWebUrl)
import LinkTree qualified
import Numeric.Natural (Natural)
import OwnedCollection
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

addTests :: TestTree
addTests =
    testGroup
        "Protected addition"
        [ testCase "the owner adds an unread article at revision zero" . withAddDatabase $ \connection owner -> do
            addArticle (Holder connection owner (pure instant)) quota (pure newIdentifier) newUrl newTitle >>= (@?= Right Accepted)
            stored <- storedArticles connection
            assertSame [StoredArticle (Article newIdentifier newTitle newUrl noTags Unread instant) 0] stored
        , testCase "an addition stores the folded title, and a stored URL keeps both titles" . withAddDatabase $ \connection owner -> do
            title <- requireRight (mkTitle "Über Straßen")
            other <- requireRight (parseArticleId "123e4567-e89b-42d3-a456-426614174011")
            forM_ [(newIdentifier, title, Accepted), (other, newTitle, AlreadyStored)] $ \(identifier, submitted, result) -> do
                addArticle (Holder connection owner (pure instant)) quota (pure identifier) newUrl submitted >>= (@?= Right result)
                SQL.query_ connection "SELECT title, title_folded FROM article" >>= (@?= [("Über Straßen" :: Text, "über strassen" :: Text)])
        , testCase "the creation time is the authorization instant in whole microseconds" . withAddDatabase $ \connection owner -> do
            let precise = UTCTime (utctDay instant) (picosecondsToDiffTime 1234567891)
            addArticle (Holder connection owner (pure precise)) quota (pure newIdentifier) newUrl newTitle >>= (@?= Right Accepted)
            stored <- storedArticles connection
            map (articleCreatedAt . storedArticle) stored @?= [UTCTime (utctDay instant) (picosecondsToDiffTime 1234000000)]
        , testCase "an add-only contributor may add, a one-article grant may not" . withAddDatabase $ \connection _ -> do
            insertArticle connection articleFixture
            insertGrant connection (contributor WholeCollection)
            child <- bearerFor zeroToken
            addArticle (Holder connection child (pure instant)) quota (pure newIdentifier) newUrl newTitle >>= (@?= Right Accepted)

            removeHolder connection
            insertGrant connection (contributor (OneArticle articleIdentifier))
            other <- requireRight (parseArticleId "123e4567-e89b-42d3-a456-426614174011")
            otherUrl <- requireRight (parseWebUrl "https://example.com/other")
            addArticle (Holder connection child (pure instant)) quota (pure other) otherUrl newTitle >>= (@?= Left StoreDenied)
            identifiers <- map (articleId . storedArticle) <$> storedArticles connection
            identifiers @?= [articleIdentifier, newIdentifier]
        , testCase "a stored URL with another title leaves one unchanged article" . withAddDatabase $ \connection owner -> do
            insertArticle connection articleFixture{storedArticle = setReadState Read (storedArticle articleFixture), storedRevision = 4}
            before <- storedArticles connection
            addArticle (Holder connection owner (pure instant)) quota (pure newIdentifier) storedUrl newTitle >>= (@?= Right AlreadyStored)
            storedArticles connection >>= assertSame before
            assertAutocommit connection
        , withAndWithoutTags "a grant with ReadArticles learns that its URL was already stored" $ checkAdditions AlreadyStored . ([AddArticles, ReadArticles] <>)
        , withAndWithoutTags "any other grant gets the same result for a new and a stored URL" $ checkAdditions Accepted . ([AddArticles] <>)
        , testCase "a URL that is stored while the addition waits for the write lock counts as stored" . withDeletionDatabase $ \path connection owner -> do
            SQL.execute_ connection "DELETE FROM article"
            SQL.withConnection path $ \writer -> do
                SQL.execute_ writer "BEGIN IMMEDIATE"
                insertArticle writer otherArticle
                blockedUntil (commitWhileWaiting writer) (addArticle (Holder connection owner (pure instant)) quota (pure missingIdentifier) newUrl newTitle) >>= (@?= Right AlreadyStored)
            storedArticles connection >>= assertSame [otherArticle]
        , testCase "a stored URL is written to the file like a new one" . withDeletionDatabase $ \path connection _ -> do
            holder <- installHolder connection [AddArticles] WholeCollection
            SQL.withConnection path $ \observer ->
                forM_ [storedUrl, freshUrl] $ \url -> do
                    before <- dataVersion observer
                    addArticle (Holder connection holder (pure instant)) quota (pure missingIdentifier) url newTitle >>= (@?= Right Accepted)
                    after <- dataVersion observer
                    assertBool ("nothing was written for " <> show (renderWebUrl url)) (after /= before)
        , testCase "a primary-key collision is a fault and changes nothing" . withAddDatabase $ \connection owner -> do
            insertArticle connection articleFixture
            before <- storedArticles connection
            addArticle (Holder connection owner (pure instant)) quota (pure articleIdentifier) newUrl newTitle >>= (@?= Left StoreFault)
            storedArticles connection >>= assertSame before
            assertAutocommit connection
        , testCase "authorization and the generator run inside the write transaction" . withAddDatabase $ \connection owner -> do
            samples <- newIORef ([] :: [(Text, Bool)])
            let inside label = do
                    autocommit <- Direct.getAutoCommit (connectionHandle connection)
                    modifyIORef' samples ((label, autocommit) :)
                clock = inside "clock" >> pure instant
                generate = inside "generator" >> pure newIdentifier
            addArticle (Holder connection owner clock) quota generate newUrl newTitle >>= (@?= Right Accepted)
            readIORef samples >>= (@?= [("generator", False), ("clock", False)])
        , testCase "an exception from the generator rolls the addition back" . withAddDatabase $ \connection owner -> do
            result <- try @ErrorCall (addArticle (Holder connection owner (pure instant)) quota (throwIO (ErrorCall "generator failed")) newUrl newTitle)
            either (const (pure ())) (const (assertFailure "the exception was not propagated")) result
            storedArticles connection >>= assertSame []
            assertAutocommit connection
        , testCase "cancellation inside the transaction rolls the addition back" . withAddDatabase $ \connection owner -> do
            entered <- newEmptyMVar
            release <- newEmptyMVar
            finished <- newEmptyMVar
            let generate = putMVar entered () >> takeMVar release >> pure newIdentifier
            worker <- forkFinally (addArticle (Holder connection owner (pure instant)) quota generate newUrl newTitle) (putMVar finished)

            await (takeMVar entered)
            killThread worker
            outcome <- await (takeMVar finished)
            putMVar release ()

            either (const (pure ())) (const (assertFailure "the addition was not cancelled")) outcome
            storedArticles connection >>= assertSame []
            assertAutocommit connection
        ]
  where
    checkAdditions known required = withAddDatabase $ \connection _ -> forM_ otherPermissionSets $ \others -> do
        let permissions = required <> others
        holder <- SQL.withTransaction connection $ do
            SQL.execute_ connection "DELETE FROM article"
            SQL.execute_ connection "DELETE FROM capability WHERE depth = 1"
            insertArticle connection articleFixture
            installHolder connection permissions WholeCollection
        let add = addArticle (Holder connection holder (pure instant)) quota

        fresh <- add (pure newIdentifier) newUrl newTitle
        repeated <- add (pure missingIdentifier) newUrl newTitle
        stored <- add (pure missingIdentifier) storedUrl newTitle

        (permissions, [fresh, repeated, stored]) @?= (permissions, map Right [Accepted, known, known])
        identifiers <- map (articleId . storedArticle) <$> storedArticles connection
        identifiers @?= [articleIdentifier, newIdentifier]
    contributor scope =
        StoredGrant
            { storedGrant = GrantSnapshot childIdentifier (Just rootIdentifier) scope (Set.singleton AddArticles) (Just deadline) 1 Nothing Nothing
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
                    result <- addArticle (Holder connection owner (pure instant)) limit (pure missingIdentifier) freshUrl newTitle
                    (limit, result) @?= (limit, Right expected)
                    count <- length <$> storedArticles connection
                    count @?= if expected == Accepted then 3 else 2
        , testCase "a full collection treats a new and a stored URL alike and writes neither" $
            forM_ [[AddArticles], [AddArticles, ReadArticles], [minBound .. maxBound]] $ \permissions -> withDeletionDatabase $ \path connection _ -> do
                holder <- installHolder connection permissions WholeCollection
                SQL.withConnection path $ \observer -> do
                    before <- dataVersion observer
                    forM_ [freshUrl, storedUrl] $ \url -> do
                        result <- addArticle (Holder connection holder (pure instant)) 2 (assertFailure "an identifier was generated") url newTitle
                        (permissions, result) @?= (permissions, Right CollectionFull)
                    dataVersion observer >>= (@?= before)
                storedArticles connection >>= assertSame [articleFixture, otherArticle]
                assertAutocommit connection
        , testCase "a deletion makes room for one article" . withDeletionDatabase $ \_ connection owner -> do
            let add = addArticle (Holder connection owner (pure instant)) 2
            deleteArticle (Holder connection owner (pure instant)) articleIdentifier >>= (@?= Right ())
            add (pure missingIdentifier) freshUrl newTitle >>= (@?= Right Accepted)
            add (pure articleIdentifier) storedUrl newTitle >>= (@?= Right CollectionFull)
        , testCase "a grant that may not add is denied before the articles are counted" . withDeletionDatabase $ \_ connection _ -> do
            holder <- installHolder connection (filter (/= AddArticles) [minBound .. maxBound]) WholeCollection
            SQL.execute_ connection "ALTER TABLE article RENAME TO hidden"
            addArticle (Holder connection holder (pure instant)) 2 (pure missingIdentifier) freshUrl newTitle >>= (@?= Left StoreDenied)
        , testCase "only one of two connections gets the last free place" . withDeletionDatabase $ \path connection owner ->
            competing path connection owner 3 >>= (@?= (Right Accepted, Right CollectionFull))
        ]

------------------------------------------------------------------------
-- Limited additions
------------------------------------------------------------------------

limitTests :: TestTree
limitTests =
    testGroup
        "Limited additions"
        [ testCase "without ReadArticles, every accepted addition counts, also with a stored URL" $
            forM_ [[AddArticles], filter (/= ReadArticles) [minBound .. maxBound]] $ \permissions ->
                checkAdditions permissions 3 [(freshUrl, Accepted, 2), (freshUrl, Accepted, 1), (storedUrl, Accepted, 0), (lastUrl, LinkUsedUp, 0), (storedUrl, LinkUsedUp, 0)]
        , testCase "with ReadArticles, a stored URL doesn’t count until the link is used up" $
            forM_ [[AddArticles, ReadArticles], [minBound .. maxBound]] $ \permissions ->
                checkAdditions permissions 2 [(storedUrl, AlreadyStored, 2), (freshUrl, Accepted, 1), (freshUrl, AlreadyStored, 1), (lastUrl, Accepted, 0), (missingUrl, LinkUsedUp, 0), (storedUrl, LinkUsedUp, 0)]
        , testCase "an addition changes no other field and no other grant" . withDeletionDatabase $ \_ connection _ -> do
            installTree connection
            SQL.execute_ connection "INSERT INTO capability_permission SELECT id, 'add' FROM capability WHERE depth = 1"
            SQL.execute_ connection "UPDATE capability SET additions_left = 2 WHERE depth = 1"
            holder <- installLimited connection (Just 2) [AddArticles] WholeCollection
            before <- LinkTree.storedGrants connection

            addArticle (Holder connection holder (pure instant)) quota (pure missingIdentifier) freshUrl newTitle >>= (@?= Right Accepted)
            LinkTree.storedGrants connection >>= assertSame [if storedTokenHash stored == zeroDigest then stored{storedGrant = (storedGrant stored){grantAdditionsLeft = Just 1}} else stored | stored <- before]
        , testCase "without ReadArticles, a new and a stored URL run the same statements" . withDeletionDatabase $ \_ connection _ -> do
            holder <- installLimited connection (Just 2) (filter (/= ReadArticles) [minBound .. maxBound]) WholeCollection
            [stored, fresh] <- forM [storedUrl, freshUrl] $ \url ->
                map (Text.replace (renderWebUrl url) "URL") <$> statementsOf connection (addArticle (Holder connection holder (pure instant)) quota (pure missingIdentifier) url newTitle)
            fresh @?= stored
            additionsLeft connection >>= (@?= Just 0)
        , testCase "a used-up link is refused before the articles are counted" . withDeletionDatabase $ \_ connection _ -> do
            holder <- installLimited connection (Just 0) [minBound .. maxBound] WholeCollection
            SQL.execute_ connection "ALTER TABLE article RENAME TO hidden"
            previewAddition (Holder connection holder (pure instant)) 2 freshUrl >>= (@?= Right LinkUsedUp)
            addArticle (Holder connection holder (pure instant)) 2 (assertFailure "an identifier was generated") freshUrl newTitle >>= (@?= Right LinkUsedUp)
            assertAutocommit connection
        , testCase "an addition that stores nothing doesn’t count" . withDeletionDatabase $ \path connection _ -> do
            holder <- installLimited connection (Just 1) [AddArticles] WholeCollection
            let add limit generate = addArticle (Holder connection holder (pure instant)) limit generate freshUrl newTitle

            add 2 (pure missingIdentifier) >>= (@?= Right CollectionFull)
            add quota (pure articleIdentifier) >>= (@?= Left StoreFault)
            try (add quota (throwIO CallbackFailure)) >>= (@?= Left CallbackFailure)
            SQL.withConnection path $ \reader -> do
                SQL.execute_ reader "BEGIN DEFERRED"
                storedArticles reader >>= assertSame [articleFixture, otherArticle]
                await (add quota (pure missingIdentifier)) >>= (@?= Left StoreBusy)
                SQL.execute_ reader "ROLLBACK"
            storedArticles connection >>= assertSame [articleFixture, otherArticle]
            additionsLeft connection >>= (@?= Just 1)

            add quota (pure missingIdentifier) >>= (@?= Right Accepted)
            additionsLeft connection >>= (@?= Just 0)
        , testCase "an addition that can’t be counted is corruption and stores nothing" . withDeletionDatabase $ \_ connection _ -> do
            holder <- installLimited connection (Just 1) [AddArticles] WholeCollection
            -- A damaged index has the same effect as this trigger: the statement changes no row and doesn’t fail.
            SQL.execute_ connection "CREATE TRIGGER uncounted BEFORE UPDATE OF additions_left ON capability BEGIN SELECT RAISE(IGNORE); END"
            addArticle (Holder connection holder (pure instant)) quota (pure missingIdentifier) freshUrl newTitle >>= (@?= Left StoreCorrupt)
            storedArticles connection >>= assertSame [articleFixture, otherArticle]
            assertAutocommit connection
        , testCase "a deleted article gives no addition back" . withDeletionDatabase $ \_ connection owner -> do
            holder <- installLimited connection (Just 1) [AddArticles] WholeCollection
            addArticle (Holder connection holder (pure instant)) quota (pure missingIdentifier) freshUrl newTitle >>= (@?= Right Accepted)
            deleteArticle (Holder connection owner (pure instant)) missingIdentifier >>= (@?= Right ())
            addArticle (Holder connection holder (pure instant)) quota (pure missingIdentifier) freshUrl newTitle >>= (@?= Right LinkUsedUp)
        , testCase "only one of two connections gets the last addition" $
            forM_ [[AddArticles], [minBound .. maxBound]] $ \permissions -> withDeletionDatabase $ \path connection _ -> do
                holder <- installLimited connection (Just 1) permissions WholeCollection
                competing path connection holder quota >>= (@?= (Right Accepted, Right LinkUsedUp))
                additionsLeft connection >>= (@?= Just 0)
        ]
  where
    -- Each addition comes after its preview, which has to return the same and to leave the number as it is.
    checkAdditions permissions limit additions = withDeletionDatabase $ \_ connection _ -> do
        holder <- installLimited connection (Just limit) permissions WholeCollection
        results <- forM (zip identifiers additions) $ \(identifier, (url, _, _)) -> do
            previewed <- previewAddition (Holder connection holder (pure instant)) quota url
            before <- additionsLeft connection
            added <- addArticle (Holder connection holder (pure instant)) quota (pure identifier) url newTitle
            after <- additionsLeft connection
            pure ((previewed, before), (added, after))
        results @?= [((Right result, Just before), (Right result, Just after)) | (before, (_, result, after)) <- zip (limit : [after | (_, _, after) <- additions]) additions]
    identifiers = [valid (parseArticleId ("123e4567-e89b-42d3-a456-42661417403" <> Text.show number)) | number <- [0 .. 9 :: Int]]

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
                    previewAddition (Holder connection owner (pure instant)) limit url >>= requireRight
                dataVersion observer >>= (@?= before)
                storedArticles connection >>= assertSame [articleFixture, otherArticle]
                assertAutocommit connection
        , testCase "a preview doesn’t wait for another connection that writes" . withDeletionDatabase $ \path connection owner ->
            SQL.withConnection path $ \writer -> do
                SQL.execute_ writer "BEGIN IMMEDIATE"
                previewAddition (Holder connection owner (pure instant)) 3 freshUrl >>= (@?= Right Accepted)
                SQL.execute_ writer "ROLLBACK"
        , testCase "a bearer that may not add is denied before the articles are counted" . withDeletionDatabase $ \_ connection _ -> do
            contributor <- installHolder connection [AddArticles] WholeCollection
            previewAddition (Holder connection contributor (pure instant)) 2 freshUrl >>= (@?= Right CollectionFull)

            SQL.execute_ connection "ALTER TABLE article RENAME TO hidden"
            previewAddition (Holder connection contributor (pure deadline)) 2 freshUrl >>= (@?= Left StoreDenied)
            removeHolder connection
            previewAddition (Holder connection contributor (pure instant)) 2 freshUrl >>= (@?= Left StoreDenied)
            forM_ [(filter (/= AddArticles) [minBound .. maxBound], WholeCollection), ([minBound .. maxBound], OneArticle articleIdentifier)] $ \(permissions, scope) -> do
                holder <- installHolder connection permissions scope
                previewAddition (Holder connection holder (pure instant)) 2 freshUrl >>= (@?= Left StoreDenied)
                removeHolder connection
        , testCase "a preview looks for the URL only for a grant with ReadArticles and only if there is a free place" . withDeletionDatabase $ \_ connection owner -> do
            contributor <- installHolder connection (filter (/= ReadArticles) [minBound .. maxBound]) WholeCollection
            let statements holder limit url = statementsOf connection (previewAddition (Holder connection holder (pure instant)) limit url)

            fresh <- statements contributor 3 freshUrl
            statements contributor 3 storedUrl >>= (@?= fresh)
            assertBool "the articles were not counted" (any (Text.isInfixOf "count(*)") fresh)

            forM_ [(2, False), (3, True)] $ \(limit, expected) -> forM_ [freshUrl, storedUrl] $ \url -> do
                asked <- any (Text.isInfixOf (renderWebUrl url)) <$> statements owner limit url
                (limit, asked) @?= (limit, expected)
        ]
  where
    checkPreviews known required = withDeletionDatabase $ \_ connection _ -> forM_ otherPermissionSets $ \others -> do
        holder <- SQL.withTransaction connection $ do
            SQL.execute connection "DELETE FROM article WHERE url = ?" (Only (renderWebUrl freshUrl))
            removeHolder connection
            installHolder connection (required <> others) WholeCollection

        results <- forM [(2, freshUrl), (2, storedUrl), (3, storedUrl), (3, freshUrl)] $ \(limit, url) -> do
            previewed <- previewAddition (Holder connection holder (pure instant)) limit url
            added <- addArticle (Holder connection holder (pure instant)) limit (pure missingIdentifier) url newTitle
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
                    deleteArticle (Holder connection owner (pure instant)) articleIdentifier >>= (@?= Right ())
                    storedArticles connection >>= assertSame [otherArticle]
                    storedGrants connection >>= (@?= [rootIdentifier])
                    assertAutocommit connection
        , testCase "DeleteArticles alone permits a deletion, and no other permission does" $
            forM_ [[], [DeleteArticles], [minBound .. maxBound], filter (/= DeleteArticles) [minBound .. maxBound]] $ \permissions ->
                withDeletionDatabase $ \_ connection _ -> do
                    holder <- installHolder connection permissions WholeCollection
                    result <- deleteArticle (Holder connection holder (pure instant)) articleIdentifier
                    remaining <- storedArticles connection
                    let allowed = DeleteArticles `elem` permissions
                    result @?= if allowed then Right () else Left StoreDenied
                    assertSame (if allowed then [otherArticle] else [articleFixture, otherArticle]) remaining
        , testCase "a one-article grant deletes its article and then no longer exists" . withDeletionDatabase $ \_ connection _ -> do
            holder <- installHolder connection [DeleteArticles] (OneArticle articleIdentifier)
            forM_ [newIdentifier, missingIdentifier] $ deleteArticle (Holder connection holder (pure instant)) >=> (@?= Left StoreDenied)
            storedArticles connection >>= assertSame [articleFixture, otherArticle]

            deleteArticle (Holder connection holder (pure instant)) articleIdentifier >>= (@?= Right ())
            storedArticles connection >>= assertSame [otherArticle]
            storedGrants connection >>= (@?= [rootIdentifier])
            deleteArticle (Holder connection holder (pure instant)) articleIdentifier >>= (@?= Left StoreDenied)
        , testCase "only the grants scoped to the article and their descendants go with it" . withDeletionDatabase $ \_ connection owner -> do
            installTree connection
            storedGrants connection >>= (@?= [rootIdentifier, wholeGrant, scopedGrant, scopedChild, otherGrant])

            deleteArticle (Holder connection owner (pure instant)) articleIdentifier >>= (@?= Right ())
            storedGrants connection >>= (@?= [rootIdentifier, wholeGrant, otherGrant])
            SQL.query_ connection "SELECT count(*) FROM capability_permission WHERE capability_id NOT IN (SELECT id FROM capability)" >>= (@?= [Only (0 :: Int64)])
        , testCase "a missing article gives the same result and changes nothing" . withDeletionDatabase $ \_ connection owner -> do
            installTree connection
            before <- SQL.query_ connection "SELECT total_changes()" :: IO [Only Int64]
            deleteArticle (Holder connection owner (pure instant)) missingIdentifier >>= (@?= Right ())
            SQL.query_ connection "SELECT total_changes()" >>= (@?= before)
            storedArticles connection >>= assertSame [articleFixture, otherArticle]
        , testCase "a denial precedes any access to articles" . withDeletionDatabase $ \_ connection _ -> do
            holder <- installHolder connection [ReadArticles] WholeCollection
            SQL.execute_ connection "PRAGMA foreign_keys = OFF"
            SQL.execute_ connection "DROP TABLE article"
            SQL.execute_ connection "PRAGMA foreign_keys = ON"
            deleteArticle (Holder connection holder (pure instant)) articleIdentifier >>= (@?= Left StoreDenied)
        , testCase "expired and revoked bearers are denied" . withDeletionDatabase $ \_ connection _ -> do
            holder <- installHolder connection [DeleteArticles] WholeCollection
            deleteArticle (Holder connection holder (pure deadline)) articleIdentifier >>= (@?= Left StoreDenied)
            removeHolder connection
            deleteArticle (Holder connection holder (pure instant)) articleIdentifier >>= (@?= Left StoreDenied)
            storedArticles connection >>= assertSame [articleFixture, otherArticle]
        , testCase "a grant that expires while its deletion waits for the write lock is denied" . withDeletionDatabase $ \path connection _ -> do
            holder <- installHolder connection [DeleteArticles] WholeCollection
            now <- newIORef instant
            SQL.withConnection path $ \writer -> do
                SQL.execute_ writer "BEGIN IMMEDIATE"
                let release = writeIORef now deadline >> SQL.execute_ writer "ROLLBACK"
                blockedUntil release (deleteArticle (Holder connection holder (readIORef now)) articleIdentifier) >>= (@?= Left StoreDenied)
            storedArticles connection >>= assertSame [articleFixture, otherArticle]
        , testCase "a grant that is revoked while its deletion waits for the write lock is denied" . withDeletionDatabase $ \path connection _ -> do
            holder <- installHolder connection [DeleteArticles] WholeCollection
            SQL.withConnection path $ \writer -> do
                SQL.execute_ writer "PRAGMA foreign_keys = ON"
                SQL.execute_ writer "BEGIN IMMEDIATE"
                SQL.execute writer "DELETE FROM capability WHERE token_hash = ?" (Only zeroDigest)
                blockedUntil (commitWhileWaiting writer) (deleteArticle (Holder connection holder (pure instant)) articleIdentifier) >>= (@?= Left StoreDenied)
            storedArticles connection >>= assertSame [articleFixture, otherArticle]
        , testCase "a checked request keeps its article after another check" . withDeletionDatabase $ \_ connection owner -> do
            result <- runWriteTransaction (Holder connection owner (pure instant)) $ do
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
                await (deleteArticle (Holder connection owner (pure instant)) articleIdentifier) >>= (@?= Left StoreBusy)
                await (deleteArticle (Holder connection owner (pure instant)) missingIdentifier) >>= (@?= Left StoreBusy)
                SQL.execute_ reader "ROLLBACK"
            assertNothingDeleted connection
        ]
  where
    deleteBoth connection owner clock =
        runWriteTransaction (Holder connection owner clock) $ do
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
missingIdentifier = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174099")
newIdentifier = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174010")

newUrl, storedUrl, freshUrl, lastUrl, missingUrl :: WebUrl
newUrl = valid (parseWebUrl "https://example.com/new")
freshUrl = valid (parseWebUrl "https://example.com/fresh")
lastUrl = valid (parseWebUrl "https://example.com/last")
missingUrl = valid (parseWebUrl "https://example.com/missing")
storedUrl = articleUrl (storedArticle articleFixture)

newTitle :: Title
newTitle = valid (mkTitle "A new article")

-- | A second article, with the identifier and URL that additions use.
otherArticle :: StoredArticle
otherArticle = articleFixture{storedArticle = setReadState Read (storedArticle articleFixture){articleId = newIdentifier, articleUrl = newUrl}, storedRevision = 7}

wholeGrant, scopedGrant, scopedChild, otherGrant :: CapabilityId
wholeGrant = valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174021")
scopedGrant = valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174022")
scopedChild = valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174023")
otherGrant = valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174024")

-- | Every set of the permissions that change neither whether an addition is allowed nor what it returns, without ChangeTags.
otherPermissionSets :: [[Permission]]
otherPermissionSets = filterM (const [False, True]) (filter (`notElem` [AddArticles, ReadArticles, ChangeTags]) [minBound .. maxBound])

-- | A test for the 'otherPermissionSets' and one for the same sets with ChangeTags, because a single one can take too long on a slow disk.
withAndWithoutTags :: String -> ([Permission] -> Assertion) -> TestTree
withAndWithoutTags name check = testGroup name [testCase "without ChangeTags" (check []), testCase "with ChangeTags" (check [ChangeTags])]

quota :: Natural
quota = 5000

withAddDatabase :: (Connection -> Bearer -> IO a) -> IO a
withAddDatabase = withOwner [] . const

withDeletionDatabase :: (FilePath -> Connection -> Bearer -> IO a) -> IO a
withDeletionDatabase = withOwner [articleFixture, otherArticle]

installHolder :: Connection -> [Permission] -> Scope -> IO Bearer
installHolder connection = installLimited connection Nothing

installLimited :: Connection -> Maybe Natural -> [Permission] -> Scope -> IO Bearer
installLimited connection additions permissions scope = do
    insertGrant connection (StoredGrant (GrantSnapshot childIdentifier (Just rootIdentifier) scope (Set.fromList permissions) (Just deadline) 1 Nothing additions) zeroDigest Nothing)
    bearerFor zeroToken

-- | How many additions the grant of 'installLimited' has left.
additionsLeft :: Connection -> IO (Maybe Natural)
additionsLeft connection = do
    rows <- SQL.query connection "SELECT additions_left FROM capability WHERE token_hash = ?" (Only zeroDigest)
    case rows of
        [Only left] -> pure (fromInteger <$> left)
        _ -> assertFailure "there is not one such grant"

removeHolder :: Connection -> IO ()
removeHolder connection = SQL.execute connection "DELETE FROM capability WHERE token_hash = ?" (Only zeroDigest)

-- | Install a grant for the whole collection, one below it for the first article with a child, and one beside them for the other article.
installTree :: Connection -> IO ()
installTree connection =
    forM_ (zip [1 ..] tree) $ \(seed, (identifier, parent, scope, depth)) ->
        insertGrant connection (StoredGrant (GrantSnapshot identifier (Just parent) scope (Set.fromList [DeleteArticles, Delegate]) (Just deadline) depth Nothing Nothing) (ByteString.replicate 32 seed) Nothing)
  where
    tree =
        [ (wholeGrant, rootIdentifier, WholeCollection, 1)
        , (scopedGrant, wholeGrant, OneArticle articleIdentifier, 2)
        , (scopedChild, scopedGrant, OneArticle articleIdentifier, 3)
        , (otherGrant, wholeGrant, OneArticle newIdentifier, 2)
        ]

storedGrants :: Connection -> IO [CapabilityId]
storedGrants connection = do
    rows <- SQL.query_ connection "SELECT id FROM capability ORDER BY id" :: IO [Only ByteString]
    traverse (\(Only bytes) -> requireRight (fromCapabilityBytes bytes)) rows

-- | The statements that a successful operation runs, with their parameters.
statementsOf :: (Show e) => Connection -> IO (Either e a) -> IO [Text]
statementsOf connection operation = do
    recorded <- newIORef []
    SQL.setTrace connection (Just (\statement -> modifyIORef' recorded (statement :)))
    _ <- operation >>= requireRight
    SQL.setTrace connection Nothing
    reverse <$> readIORef recorded

-- | Hold an addition inside its transaction until one with another URL waits for it on a second connection, and return both results.
competing :: FilePath -> Connection -> Bearer -> Natural -> IO (Either StoreError AddResult, Either StoreError AddResult)
competing path connection bearer limit = do
    entered <- newEmptyMVar
    release <- newEmptyMVar
    finished <- newEmptyMVar
    let generate = putMVar entered () >> takeMVar release >> pure missingIdentifier
        first = addArticle (Holder connection bearer (pure instant)) limit generate freshUrl newTitle

    bracket (forkFinally first (putMVar finished)) killThread $ \_ -> do
        await (takeMVar entered)
        second <- withFileAt path $ \other ->
            blockedUntil (putMVar release ()) (addArticle (Holder other bearer (pure instant)) limit (assertFailure "an identifier was generated") lastUrl newTitle)
        results <- (,) <$> (await (takeMVar finished) >>= either throwIO pure) <*> requireRight second
        urls <- map (articleUrl . storedArticle) <$> storedArticles connection
        assertSame [storedUrl, newUrl, freshUrl] urls
        pure results
