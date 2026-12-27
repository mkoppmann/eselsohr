{- |
Module      : LinkTests
Description : Protected link issuance tests
-}
module LinkTests (linkTests) where

import Control.Concurrent (forkFinally, killThread, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (AsyncException (..), bracket, fromException, throwIO, try)
import Control.Monad (forM_, unless, void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Base64.URL qualified as Base64
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime, addUTCTime, nominalDay)
import Database.SQLite.Simple (Connection (..), Only (..))
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3.Direct qualified as Direct
import Eselsohr.Capability
import Eselsohr.Id (ArticleId, CapabilityId, parseArticleId, parseCapabilityId)
import Eselsohr.Link
import Eselsohr.Store (DescribedGrant (..), GrantDescription (..), GrantSummary (..), IssueResult (..), IssuedLink (..))
import Eselsohr.Store.SQLite.Articles (StoreError (..), runWriteTransaction)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerHash, parseBearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Grants (describeGrant)
import Eselsohr.Store.SQLite.Links
import LinkTree (everyPermission, instant, named, otherIdentifier, storedGrants, withGrants)
import OwnedCollection (bearerFor, goldenDigest, goldenToken, ownerFixture, zeroDigest, zeroToken)
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

linkTests :: TestTree
linkTests = testGroup "Protected issuance" [storedTests, boundTests, orderTests, limitTests, failureTests]

------------------------------------------------------------------------
-- Stored links
------------------------------------------------------------------------

storedTests :: TestTree
storedTests =
    testGroup
        "Stored links"
        [ testCase "the child has the requested values, and the bearer its authority" . withLinkDatabase $ \_ connection owner -> do
            let requests =
                    [ (LinkRequest (Set.fromList [ReadArticles, AddArticles]) LinkToCollection (days 7) Nothing False Nothing, WholeCollection collection, Set.empty)
                    , (LinkRequest Set.empty LinkToCollection (days 7) Nothing False Nothing, WholeCollection collection, Set.empty)
                    , (LinkRequest everyPermission (LinkToArticle articleIdentifier) (days 7) (Just (named "Book club")) False Nothing, OneArticle collection articleIdentifier, everyPermission)
                    ]
            forM_ requests $ \(request, scope, issuable) -> do
                before <- storedGrants connection
                IssuedLink text _ grant <- issue connection owner request >>= requireIssued
                grant @?= GrantSummary (requestedPermissions request) scope (Just (daysAfter 7 instant)) issuable Nothing

                issued <- requireRight (parseBearer text)
                describeGrant connection issued (pure instant) >>= (@?= Right (UsableGrant (DescribedGrant instant grant)))
                describeGrant connection issued (pure (daysAfter 7 instant)) >>= (@?= Left StoreDenied)

                added <- filter (`notElem` before) <$> storedGrants connection
                map (\stored -> (grantParentId (storedGrant stored), grantDepth (storedGrant stored), storedPetname stored)) added @?= [(Just rootIdentifier, 1, renderLinkName <$> requestedName request)]
                map storedTokenHash added @?= [bearerHash issued]
        , testCase "a limit of additions is stored with AddArticles, and left out without it" . withLinkDatabase $ \_ connection owner ->
            forM_ [(1, everyPermission, Just 1), (1000, Set.singleton AddArticles, Just 1000), (5, Set.delete AddArticles everyPermission, Nothing)] $ \(count, permissions, additions) -> do
                before <- storedGrants connection
                let request = readRequest{requestedPermissions = permissions, requestedAdditions = Just (valid (mkAdditionLimit count))}
                IssuedLink text _ grant <- issue connection owner request >>= requireIssued
                (summaryPermissions grant, summaryAdditionsLeft grant) @?= (permissions, additions)
                summaryIssuable grant @?= if Delegate `Set.member` permissions then Set.delete AddArticles permissions else Set.empty

                issued <- requireRight (parseBearer text)
                describeGrant connection issued (pure instant) >>= (@?= Right (UsableGrant (DescribedGrant instant grant)))
                added <- filter (`notElem` before) <$> storedGrants connection
                map (grantAdditionsLeft . storedGrant) added @?= [additions]
        , testCase "the identifier and the secret consist of the generated bytes" . withLinkDatabase $ \_ connection owner -> do
            randomBytes <- ascendingBytes 0xd0
            IssuedLink text _ _ <- issueLink connection owner (pure instant) linkLimits randomBytes readRequest >>= requireIssued
            Base64.decodeUnpadded (encodedSecret text) @?= Right (ByteString.pack [0xe0 .. 0xff])
            generated <- requireRight (parseCapabilityId "d0d1d2d3-d4d5-46d7-98d9-dadbdcdddedf")
            storedGrants connection >>= (@?= [rootIdentifier, generated]) . map (grantId . storedGrant)
        , testCase "two links with the same settings have different identifiers and secrets" . withLinkDatabase $ \_ connection owner -> do
            randomBytes <- countingBytes
            texts <- mapM (\_ -> issuedBearer <$> (issueLink connection owner (pure instant) linkLimits randomBytes readRequest >>= requireIssued)) [1, 2 :: Int]
            Set.size (Set.fromList (map encodedSecret texts)) @?= 2
            grants <- storedGrants connection
            Set.size (Set.fromList (map (grantId . storedGrant) grants)) @?= 3
        , testCase "neither the database file nor its journal contains the secret" . withLinkDatabase $ \path connection owner -> do
            IssuedLink text _ _ <- issue connection owner readRequest >>= requireIssued
            digest <- bearerHash <$> requireRight (parseBearer text)
            secret <- requireRight (Base64.decodeUnpadded (encodedSecret text))
            let check file = do
                    contents <- ByteString.readFile file
                    assertBool ("no hash in " <> file) (digest `ByteString.isInfixOf` contents)
                    assertBool ("raw secret in " <> file) (not (secret `ByteString.isInfixOf` contents))
                    assertBool ("encoded secret in " <> file) (not (encodedSecret text `ByteString.isInfixOf` contents))
            check path
            -- The journal of the next change contains the pages from before it.
            SQL.execute_ connection "BEGIN IMMEDIATE"
            SQL.execute_ connection "DELETE FROM capability"
            check (path <> "-journal")
            SQL.execute_ connection "ROLLBACK"
        ]

------------------------------------------------------------------------
-- Bounds of the presented grant
------------------------------------------------------------------------

boundTests :: TestTree
boundTests =
    testGroup
        "Bounds"
        [ testCase "a link has no permission that its parent lacks" $
            forM_ [minBound .. maxBound] $ \missing -> withLinkDatabase $ \_ connection _ -> do
                let held = Set.delete missing everyPermission
                holder <- installHolder connection held (WholeCollection collection) (daysAfter 30 instant)
                before <- storedGrants connection

                issue connection holder readRequest{requestedPermissions = Set.singleton missing} >>= assertLeft StoreDenied
                issue connection holder readRequest{requestedPermissions = everyPermission} >>= assertLeft StoreDenied
                storedGrants connection >>= assertSame before

                result <- issue connection holder readRequest{requestedPermissions = held}
                if missing == Delegate then assertLeft StoreDenied result else void (requireIssued result)
        , testCase "no link below one with limited additions can add articles, whatever limit it has" . withLinkDatabase $ \_ connection _ -> do
            holder <- installHolder connection everyPermission (WholeCollection collection) (daysAfter 30 instant)
            SQL.execute connection "UPDATE capability SET additions_left = 3 WHERE token_hash = ?" (Only zeroDigest)
            before <- storedGrants connection
            forM_ [Nothing, Just (valid (mkAdditionLimit 1))] $ \limit ->
                issue connection holder readRequest{requestedPermissions = Set.singleton AddArticles, requestedAdditions = limit} >>= assertLeft StoreDenied
            storedGrants connection >>= assertSame before

            grant <- describeGrant connection holder (pure instant) >>= requireRight >>= requireUsable
            void (issue connection holder readRequest{requestedPermissions = summaryIssuable grant} >>= requireIssued)
        , testCase "a link below a one-article link reaches only this article" . withLinkDatabase $ \_ connection _ -> do
            holder <- installHolder connection everyPermission (OneArticle collection articleIdentifier) (daysAfter 30 instant)
            before <- storedGrants connection
            forM_ [LinkToCollection, LinkToArticle otherIdentifier, LinkToArticle missingIdentifier] $ \scope ->
                issue connection holder readRequest{requestedScope = scope} >>= assertLeft StoreDenied
            storedGrants connection >>= assertSame before

            IssuedLink _ _ grant <- issue connection holder readRequest{requestedScope = LinkToArticle articleIdentifier} >>= requireIssued
            summaryScope grant @?= OneArticle collection articleIdentifier
        , testCase "a link never outlives its parent" $
            forM_ [(1, daysAfter 1 instant), (3, parentDeadline), (4, parentDeadline), (36500, parentDeadline)] $ \(lifetime, expected) ->
                withLinkDatabase $ \_ connection _ -> do
                    holder <- installHolder connection everyPermission (WholeCollection collection) parentDeadline
                    IssuedLink _ _ grant <- issue connection holder readRequest{requestedLifetime = days lifetime} >>= requireIssued
                    (lifetime, summaryExpiresAt grant) @?= (lifetime, Just expected)
        , testCase "a deadline is based on the sampled time in whole microseconds, which the result contains" . withLinkDatabase $ \_ connection owner -> do
            let precise = addUTCTime 0.0000019 instant
                whole = addUTCTime 0.000001 instant
            IssuedLink _ sampled grant <- issueLink connection owner (pure precise) linkLimits fixedBytes readRequest >>= requireIssued
            (sampled, summaryExpiresAt grant) @?= (whole, Just (daysAfter 7 whole))
        , testCase "the last link that may issue is at depth three" . withLinkDatabase $ \_ connection owner -> do
            randomBytes <- countingBytes
            let below bearer = issueLink connection bearer (pure instant) linkLimits randomBytes readRequest{requestedPermissions = everyPermission}
                descend bearer = below bearer >>= requireIssued >>= requireRight . parseBearer . issuedBearer
            fourth <- descend owner >>= descend >>= descend >>= descend
            below fourth >>= assertLeft StoreDenied
            depths <- map (grantDepth . storedGrant) <$> storedGrants connection
            depths @?= [0, 1, 2, 3, 4]

            grant <- describeGrant connection fourth (pure instant) >>= requireRight >>= requireUsable
            (summaryPermissions grant, summaryIssuable grant) @?= (Set.fromList [ReadArticles, AddArticles, ChangeTitles, ChangeTags, ChangeReadState, DeleteArticles], Set.empty)
        , testCase "expired and revoked bearers issue nothing" . withLinkDatabase $ \_ connection _ -> do
            holder <- installHolder connection everyPermission (WholeCollection collection) parentDeadline
            issueLink connection holder (pure parentDeadline) linkLimits fixedBytes readRequest >>= assertLeft StoreDenied
            SQL.execute connection "DELETE FROM capability WHERE token_hash = ?" (Only zeroDigest)
            issue connection holder readRequest >>= assertLeft StoreDenied
            assertOnlyRoot connection
        ]
  where
    parentDeadline = daysAfter 3 instant

------------------------------------------------------------------------
-- Order of the checks and other connections
------------------------------------------------------------------------

orderTests :: TestTree
orderTests =
    testGroup
        "Order"
        [ testCase "a link whose parent is revoked while its issuance waits for the write lock is denied" . withLinkDatabase $ \path connection _ -> do
            parent <- installHolder connection everyPermission (WholeCollection collection) (daysAfter 30 instant)
            holder <- issue connection parent readRequest{requestedPermissions = everyPermission} >>= requireIssued >>= requireRight . parseBearer . issuedBearer
            SQL.withConnection path $ \writer -> do
                SQL.execute_ writer "PRAGMA foreign_keys = ON"
                SQL.execute_ writer "BEGIN IMMEDIATE"
                SQL.execute writer "DELETE FROM capability WHERE token_hash = ?" (Only zeroDigest)
                blockedUntil (commitWhileWaiting writer) (issue connection holder readRequest) >>= assertLeft StoreDenied
            assertOnlyRoot connection
        , testCase "a link that expires while its issuance waits for the write lock is denied" . withLinkDatabase $ \path connection _ -> do
            holder <- installHolder connection everyPermission (WholeCollection collection) (daysAfter 30 instant)
            before <- storedGrants connection
            now <- newIORef instant
            SQL.withConnection path $ \writer -> do
                SQL.execute_ writer "BEGIN IMMEDIATE"
                let release = writeIORef now (daysAfter 30 instant) >> SQL.execute_ writer "ROLLBACK"
                blockedUntil release (issueLink connection holder (readIORef now) linkLimits fixedBytes readRequest) >>= assertLeft StoreDenied
            storedGrants connection >>= assertSame before
        , testCase "a denied request learns neither the limit nor whether an article exists" . withLinkDatabase $ \_ connection _ -> do
            holder <- installHolder connection (Set.fromList [AddArticles, Delegate]) (WholeCollection collection) (daysAfter 30 instant)
            forM_ [LinkLimits 0 0, linkLimits] $ \limits -> forM_ [articleIdentifier, missingIdentifier] $ \article ->
                issueLink connection holder (pure instant) limits fixedBytes readRequest{requestedScope = LinkToArticle article} >>= assertLeft StoreDenied
        , testCase "the clock is sampled once, and the generator runs inside the write transaction" . withLinkDatabase $ \_ connection owner -> do
            samples <- newIORef ([] :: [(Text, Bool)])
            let inside label = do
                    autocommit <- Direct.getAutoCommit (connectionHandle connection)
                    modifyIORef' samples ((label, autocommit) :)
                randomBytes count = inside "generator" >> fixedBytes count
            _ <- issueLink connection owner (inside "clock" >> pure instant) linkLimits randomBytes readRequest >>= requireIssued
            readIORef samples >>= (@?= [("generator", False), ("clock", False), ("generator", False)])
        , testCase "a checked request keeps its child after another check" . withLinkDatabase $ \_ connection owner -> do
            randomBytes <- countingBytes
            result <- runWriteTransaction connection owner (pure instant) $ do
                request <- checkIssuance randomBytes readRequest
                _ <- checkIssuance randomBytes readRequest{requestedPermissions = everyPermission, requestedLifetime = days 100}
                writeLink request
            IssuedLink text _ grant <- requireIssued result
            grant @?= GrantSummary (Set.singleton ReadArticles) (WholeCollection collection) (Just (daysAfter 7 instant)) Set.empty Nothing
            issued <- requireRight (parseBearer text)
            describeGrant connection issued (pure instant) >>= (@?= Right (UsableGrant (DescribedGrant instant grant)))
        ]

------------------------------------------------------------------------
-- Missing articles and the limit
------------------------------------------------------------------------

limitTests :: TestTree
limitTests =
    testGroup
        "Refused requests"
        [ testCase "a link to a missing article is not stored" . withLinkDatabase $ \path connection owner -> do
            holder <- installHolder connection everyPermission (WholeCollection collection) (daysAfter 30 instant)
            SQL.withConnection path $ \observer -> do
                before <- dataVersion observer
                forM_ [owner, holder] $ \bearer ->
                    issue connection bearer readRequest{requestedScope = LinkToArticle missingIdentifier} >>= assertSame (Right ArticleMissing)
                dataVersion observer >>= (@?= before)
        , testCase "the owner and other holders issue links up to their own limit" . withLinkDatabase $ \path connection owner -> do
            holder <- installHolder connection everyPermission (WholeCollection collection) (daysAfter 30 instant)
            let below bearer = issue connection bearer readRequest{requestedPermissions = everyPermission} >>= requireIssued >>= requireRight . parseBearer . issuedBearer
            second <- below holder
            third <- below second
            insertGrant connection collection (StoredGrant (GrantSnapshot expiredIdentifier (Just rootIdentifier) (OneArticle collection articleIdentifier) Set.empty (Just (addUTCTime (-1) instant)) 1 Nothing Nothing) (ByteString.replicate 32 9) Nothing)

            -- A full collection doesn’t tell whether an article exists.
            let assertFull bearer limits = forM_ [LinkToCollection, LinkToArticle articleIdentifier, LinkToArticle missingIdentifier] $ \scope ->
                    issueLink connection bearer (pure instant) limits fixedBytes readRequest{requestedScope = scope} >>= assertSame (Right LinkLimitReached)
            SQL.withConnection path $ \observer -> do
                before <- dataVersion observer
                forM_ [4, 5] $ \limit -> do
                    assertFull owner LinkLimits{ownerLimit = limit, holderLimit = 100}
                    forM_ [holder, second, third] $ \bearer -> assertFull bearer LinkLimits{ownerLimit = 100, holderLimit = limit}
                dataVersion observer >>= (@?= before)

            randomBytes <- countingBytes
            forM_ [(owner, LinkLimits{ownerLimit = 6, holderLimit = 0}), (holder, LinkLimits{ownerLimit = 0, holderLimit = 7}), (second, LinkLimits{ownerLimit = 0, holderLimit = 8}), (third, LinkLimits{ownerLimit = 0, holderLimit = 9})] $ \(bearer, limits) ->
                issueLink connection bearer (pure instant) limits randomBytes readRequest >>= requireIssued
            storedGrants connection >>= (@?= 9) . length
        , testCase "only one of two connections gets the last place" . withLinkDatabase $ \path connection owner -> do
            entered <- newEmptyMVar
            release <- newEmptyMVar
            finished <- newEmptyMVar
            let holding count = do
                    unless (count == 16) (putMVar entered () >> takeMVar release)
                    fixedBytes count

            bracket (forkFinally (issueLink connection owner (pure instant) twoLinks holding readRequest) (putMVar finished)) killThread $ \_ -> do
                await (takeMVar entered)
                second <- withFileAt path $ \other ->
                    blockedUntil (putMVar release ()) (issueLink other owner (pure instant) twoLinks (fmap (ByteString.map (+ 1)) . fixedBytes) readRequest)
                requireRight second >>= assertSame (Right LinkLimitReached)
                await (takeMVar finished) >>= either throwIO (void . requireIssued)
            storedGrants connection >>= (@?= 2) . length
        ]
  where
    twoLinks = LinkLimits 2 2

------------------------------------------------------------------------
-- Failures
------------------------------------------------------------------------

failureTests :: TestTree
failureTests =
    testGroup
        "Failures"
        [ testCase "a repeated identifier or secret stores nothing" . withLinkDatabase $ \_ connection owner -> do
            holder <- installHolder connection everyPermission (WholeCollection collection) (daysAfter 30 instant)
            before <- storedGrants connection
            rootBytes <- requireRight (toCapabilityBytes rootIdentifier)
            childBytes <- requireRight (toCapabilityBytes childIdentifier)
            let generate identifier secret count = pure (if count == 16 then identifier else secret)
                fresh = ByteString.replicate 16 0x77
                run bearer identifier secret = issueLink connection bearer (pure instant) linkLimits (generate identifier secret) readRequest

            run holder rootBytes (ByteString.replicate 32 5) >>= assertLeft StoreDenied
            run holder childBytes (ByteString.replicate 32 5) >>= assertLeft StoreDenied
            run owner childBytes (ByteString.replicate 32 5) >>= assertLeft StoreFault
            -- The secret of 'zeroToken', which the holder presents.
            run owner fresh (ByteString.replicate 32 0) >>= assertLeft StoreFault
            storedGrants connection >>= assertSame before
        , testCase "a generator that returns a wrong number of bytes stores nothing" . withLinkDatabase $ \_ connection owner -> do
            forM_ [min 15, min 31, (+ 1)] $ \wrong ->
                issueLink connection owner (pure instant) linkLimits (fixedBytes . wrong) readRequest >>= assertLeft StoreFault
            assertOnlyRoot connection
        , testCase "an exception after the insertion removes the link and its permissions" . withLinkDatabase $ \_ connection owner -> do
            clock <- failingOnSecondUse instant (throwIO CallbackFailure)
            result <- try @CallbackFailure (issueAndCheck connection owner clock)
            either (@?= CallbackFailure) (const (assertFailure "the exception was not propagated")) result
            assertOnlyRoot connection
        , testCase "cancellation after the insertion removes the link and its permissions" . withLinkDatabase $ \_ connection owner -> do
            entered <- newEmptyMVar
            blocked <- newEmptyMVar
            finished <- newEmptyMVar
            clock <- failingOnSecondUse instant (putMVar entered () >> takeMVar blocked)
            bracket (forkFinally (issueAndCheck connection owner clock) (putMVar finished)) killThread $ \worker -> do
                await (takeMVar entered)
                killThread worker
                outcome <- await (takeMVar finished)
                either ((@?= Just ThreadKilled) . fromException) (const (assertFailure "the issuance was not cancelled")) outcome
            assertOnlyRoot connection
        , testCase "a commit that a lasting read blocks stores nothing and returns no bearer" . withLinkDatabase $ \path connection owner -> do
            SQL.withConnection path $ \reader -> do
                SQL.execute_ reader "BEGIN DEFERRED"
                storedGrants reader >>= (@?= 1) . length
                await (issue connection owner readRequest) >>= assertLeft StoreBusy
                SQL.execute_ reader "ROLLBACK"
            assertOnlyRoot connection
        ]
  where
    -- The second check uses the clock again.
    issueAndCheck connection owner clock = runWriteTransaction connection owner clock $ do
        issued <- checkIssuance fixedBytes readRequest >>= writeLink
        issued <$ checkIssuance fixedBytes readRequest

------------------------------------------------------------------------
-- Fixtures and database checks
------------------------------------------------------------------------

withLinkDatabase :: (FilePath -> Connection -> Bearer -> IO a) -> IO a
withLinkDatabase use = withGrants [ownerFixture collection goldenDigest] $ \path connection ->
    bearerFor goldenToken >>= use path connection

installHolder :: Connection -> Permissions -> Scope -> UTCTime -> IO Bearer
installHolder connection permissions scope deadline = do
    insertGrant connection collection (StoredGrant (GrantSnapshot childIdentifier (Just rootIdentifier) scope permissions (Just deadline) 1 Nothing Nothing) zeroDigest Nothing)
    bearerFor zeroToken

-- | Issue a link with a new identifier and secret.
issue :: Connection -> Bearer -> LinkRequest -> IO (Either StoreError IssueResult)
issue connection bearer request = do
    seed <- length <$> storedGrants connection
    issueLink connection bearer (pure instant) linkLimits (fmap (ByteString.map (+ fromIntegral seed)) . fixedBytes) request

days :: Integer -> Lifetime
days = valid . mkLifetime

daysAfter :: Integer -> UTCTime -> UTCTime
daysAfter count = addUTCTime (fromInteger count * nominalDay)

countingBytes :: IO (Int -> IO ByteString)
countingBytes = do
    next <- newIORef 0x20
    pure $ \count -> ByteString.replicate count <$> atomicModifyIORef' next (\byte -> (byte + 1, byte))

encodedSecret :: Text -> ByteString
encodedSecret = encodeUtf8 . Text.takeWhileEnd (/= '.')

expiredIdentifier :: CapabilityId
expiredIdentifier = valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174009")

missingIdentifier :: ArticleId
missingIdentifier = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174099")

assertOnlyRoot :: Connection -> Assertion
assertOnlyRoot connection = do
    storedGrants connection >>= (@?= [rootIdentifier]) . map (grantId . storedGrant)
    SQL.query_ connection "SELECT count(*) FROM capability_permission" >>= (@?= [Only (9 :: Int)])
    SQL.query_ connection "PRAGMA foreign_key_check" >>= (@?= ([] :: [[SQL.SQLData]]))
    assertAutocommit connection
