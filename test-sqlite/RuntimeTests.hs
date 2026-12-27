{- |
Module      : RuntimeTests
Description : Presented bearer, capability, and result translation tests

The tests present bearers for real collection files to hosts with controlled clocks and random generators.
The clock of the host runs inside the transaction, where cleanup tests throw and cancel.
-}
module RuntimeTests (runtimeTests) where

import Bluefin.Eff (Eff, type (<:))
import Bluefin.IO (runEff)
import Control.Concurrent (forkFinally, forkIO, killThread, newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Exception (AsyncException (..), bracket, bracket_, fromException, throwIO, try)
import Control.Monad (forM_, replicateM, void, (>=>))
import Crypto.Random.Entropy (getEntropy)
import Data.Bifunctor (first)
import Data.ByteString qualified as ByteString
import Data.Either (isRight)
import Data.Foldable (toList)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (UTCTime, addUTCTime, nominalDay)
import Database.SQLite.Simple (Connection, Only (..), SQLError (..))
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3 qualified as SQLite
import Eselsohr.Article (Article (..), ArticleState (..), Change (..), Title, mkTitle, newArticle, rename, setReadState)
import Eselsohr.Capability
import Eselsohr.Id
import Eselsohr.Link (LinkRequest (..), LinkScope (..), OpeningValue (..), mkLifetime, mkLinkName, renderLinkName)
import Eselsohr.Listing (Filter (..), Listing (..), unlimited)
import Eselsohr.Store
import Eselsohr.Store.Runtime
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.Runtime.Result
import Eselsohr.Store.Runtime.Turns (newTurns)
import Eselsohr.Store.SQLite.Articles (StoreError (..))
import Eselsohr.Store.SQLite.Bearer (renderBearer)
import Eselsohr.Store.SQLite.Codec (StoredArticle (..), StoredGrant (..), fromTimestamp, toCapabilityBytes)
import Eselsohr.Store.SQLite.Create qualified as Create
import Eselsohr.Store.SQLite.Open (OpenError)
import Eselsohr.Store.SQLite.Open qualified as Open
import Eselsohr.WebUrl (WebUrl, parseWebUrl)
import OwnedCollection
import SqliteFixtures
import System.Directory (listDirectory, renameFile)
import System.FilePath ((</>))
import System.Posix.Files (createSymbolicLink)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

runtimeTests :: TestTree
runtimeTests = testGroup "Store runtime" [translationTests, operationTests, presentedTests, applicationTests, cleanupTests]

------------------------------------------------------------------------
-- Result translation
------------------------------------------------------------------------

translationTests :: TestTree
translationTests =
    testGroup
        "Result translation"
        [ testCase "opening errors become denials or faults" . forM_ openingRows $ \(err, expected) -> do
            operationResult @AddResult (Left err) @?= Left expected
            editResult @AddResult (Left err) @?= Left (OperationFailed expected)
        , testCase "operation errors become denials, edit failures, or faults" . forM_ operationRows $ \(err, expected, editExpected) -> do
            operationResult @AddResult (Right (Left err)) @?= Left expected
            editResult @AddResult (Right (Left err)) @?= Left editExpected
        , testCase "values pass through unchanged" $ do
            operationResult (Right (Right ownerSummary)) @?= Right ownerSummary
            editResult (Right (Right AlreadyStored)) @?= Right AlreadyStored
        , testCase "stored articles keep their revisions" $ do
            let stored = articleFixture{storedRevision = 7}
            assertBool "article or revision changed" (revised stored == Revised (storedArticle stored) (Revision 7))
        ]

openingRows :: [(OpenError, Failure)]
openingRows =
    [ (Open.Missing, Denied)
    , (Open.Busy, Fault Busy)
    , (Open.InvalidMetadata, Fault Corrupt)
    , (Open.Unavailable, Fault Unavailable)
    , (Open.UnsupportedSchema, Fault Unavailable)
    , (Open.DatabaseFault, Fault Unavailable)
    ]

-- Only an edit can report absence, revision, or conflict errors, so they become faults for every other operation.
operationRows :: [(StoreError, Failure, EditFailure)]
operationRows =
    [ (StoreDenied, Denied, OperationFailed Denied)
    , (StoreNotFound, Fault Unavailable, EditNotFound)
    , (StoreInvalidRevision, Fault Unavailable, EditInvalidRevision)
    , (StoreConflict, Fault Unavailable, EditConflict)
    , (StoreRevisionExhausted, Fault Unavailable, EditRevisionExhausted)
    , (StoreBusy, Fault Busy, OperationFailed (Fault Busy))
    , (StoreCorrupt, Fault Corrupt, OperationFailed (Fault Corrupt))
    , (StoreFault, Fault Unavailable, OperationFailed (Fault Unavailable))
    , (StoreUnconfirmed, Fault Unavailable, OperationFailed (Fault Unavailable))
    , (StoreTransactionActive, Fault Unavailable, OperationFailed (Fault Unavailable))
    ]

------------------------------------------------------------------------
-- Operations
------------------------------------------------------------------------

operationTests :: TestTree
operationTests =
    testGroup
        "Operations"
        [ testCase "operations act only on the bearer's collection" . withCollections $ \directory host -> do
            otherTitle <- requireRight (mkTitle "Other collection")
            createCollection (collectionFile directory otherCollection) otherCollection (ownerFixture otherCollection otherDigest) [retitled otherTitle 0 articleFixture]
            let owner = Holder host goldenToken
                other = Holder host otherToken
            newTitle <- requireRight (mkTitle "Changed in A")

            changeWith owner articleIdentifier newTitle (Revision 0) >>= assertSame (Right (revised (retitled newTitle 1 articleFixture)))
            listWith owner >>= assertSame (Right [revised (retitled newTitle 1 articleFixture)])
            readWith other articleIdentifier >>= assertSame (Right (Just (revised (retitled otherTitle 0 articleFixture))))
        , testCase "an addition has the time and the identifier that the host supplies" . withCollections $ \_ host -> do
            let owner = Holder host goldenToken
            generated <- requireRight (parseArticleId "20212223-2425-4627-a829-2a2b2c2d2e2f")
            url <- requireRight (parseWebUrl "https://example.com/added")
            title <- requireRight (mkTitle "Added")

            addWith owner url title >>= (@?= Right Accepted)
            readWith owner generated >>= assertSame (Right (Just (Revised (newArticle generated title url instant) (Revision 0))))
        , testCase "an addition and its preview respect the quota of the host" . withCollections $ \_ host -> do
            let holder limit = Holder host{hostQuota = limit} goldenToken
                add limit = addWith (holder limit) (articleUrl stored) (articleTitle stored)
                preview limit = previewWith (holder limit) (articleUrl stored)
                stored = storedArticle articleFixture
            forM_ [preview, add] $ \attempt -> do
                attempt 1 >>= (@?= Right CollectionFull)
                attempt 2 >>= (@?= Right AlreadyStored)
        , testCase "a lowered quota keeps every article available until enough are deleted" . withCollections $ \_ host -> do
            let owner = Holder host goldenToken
                limited = Holder host{hostQuota = 1} goldenToken
            second <- requireRight (parseArticleId "20212223-2425-4627-a829-2a2b2c2d2e2f")
            url <- requireRight (parseWebUrl "https://example.com/second")
            title <- requireRight (mkTitle "Second")
            addWith owner url title >>= (@?= Right Accepted)

            addWith limited url title >>= (@?= Right CollectionFull)
            listWith limited >>= (@?= Right 2) . fmap length
            changeWith limited articleIdentifier title (Revision 0) >>= assertRevision 1
            markWith limited articleIdentifier Read (Revision 1) >>= assertRevision 2

            deleteWith limited articleIdentifier >>= (@?= Right ())
            addWith limited url title >>= (@?= Right CollectionFull)
            deleteWith limited second >>= (@?= Right ())
            addWith limited url title >>= (@?= Right Accepted)
        , testCase "an issued link is presented like any other" . withCollections $ \_ host -> do
            let stored = storedArticle articleFixture
                grant = GrantSummary (Set.singleton ReadArticles) (OneArticle collection articleIdentifier) (Just (addUTCTime nominalDay instant)) Set.empty Nothing
            request <- LinkRequest (Set.singleton ReadArticles) (LinkToArticle articleIdentifier) <$> requireRight (mkLifetime 1) <*> pure Nothing <*> pure False <*> pure Nothing
            issued <- issueWith (Holder host goldenToken) request >>= requireRight
            text <- case issued of
                Issued (IssuedLink text issued' described) -> text <$ ((issued', described) @?= (instant, grant))
                _ -> assertFailure "no link was issued"

            let reader = Holder host text
            withPresented reader (describeGrant . presentedGrant) >>= (@?= Right (UsableGrant (DescribedGrant instant grant)))
            withPresented reader (pure . presentedCollection) >>= (@?= collection)
            readWith reader articleIdentifier >>= assertSame (Right (Just (revised articleFixture)))
            other <- requireRight (parseArticleId "123e4567-e89b-42d3-a456-426614174099")
            readWith reader other >>= assertLeft Denied
            listWith reader >>= assertLeft Denied
            addWith reader (articleUrl stored) (articleTitle stored) >>= (@?= Left Denied)
            issueWith reader request >>= assertLeft Denied
            readWith (Holder host{hostClock = pure (addUTCTime nominalDay instant)} text) articleIdentifier >>= assertLeft Denied
        , testCase "a one-time link is opened with a value from the generator of the host" . withCollections $ \_ host -> do
            randomBytes <- ascendingBytes 0x20
            let owner = Holder host{hostRandomBytes = randomBytes} goldenToken
            sent <- Holder (host{hostRandomBytes = randomBytes}) . issuedBearer <$> (issueWith owner readRequest{requestedOneTime = True} >>= requireIssued)
            value <- offerWith sent
            other <- offerWith sent
            map openingBytes [value, other] @?= [ByteString.pack [0x50 .. 0x6f], ByteString.pack [0x70 .. 0x8f]]
            openedWith sent value >>= (@?= Left Denied)
            listWith sent >>= assertLeft Denied

            opened <- openWith sent value >>= requireRight
            listWith (Holder host opened) >>= assertSame (Right [revised articleFixture])
            listWith sent >>= assertLeft Denied
            openWith sent value >>= (@?= Left Denied)
            openedWith sent value >>= (@?= Right opened)
            openedWith sent other >>= (@?= Left Denied)
        , testCase "an issued link is listed for the owner, and its holder sees no other link" . withCollections $ \_ host -> do
            let owner = Holder host goldenToken
                permissions = Set.fromList [Delegate, InspectLinks]
            request <- LinkRequest permissions LinkToCollection <$> requireRight (mkLifetime 1) <*> (Just <$> requireRight (mkLinkName "Phone")) <*> pure False <*> pure Nothing
            text <- issuedBearer <$> (issueWith owner request >>= requireIssued)

            listed <- inspectWith owner >>= requireRight
            listedAt listed @?= instant
            map (map (\link -> (renderLinkName <$> linkName link, linkPermissions link, linkTarget link, linkExpiresAt link)) . toList) (listedLinks listed) @?= [[(Just "Phone", permissions, EveryArticle, addUTCTime nominalDay instant)]]
            inspectWith (Holder host text) >>= (@?= Right (LinkList instant []))
        , testCase "a revoked link is denied like an unknown one, and revoking it can be repeated" . withCollections $ \_ host -> do
            let owner = Holder host goldenToken
            text <- issuedBearer <$> (issueWith owner readRequest >>= requireIssued)
            identifiers <- map linkId . concatMap toList . listedLinks <$> (inspectWith owner >>= requireRight)
            listWith (Holder host text) >>= assertSame (Right [revised articleFixture])

            forM_ (identifiers <> identifiers) $ revokeWith owner >=> (@?= Right ())
            listWith (Holder host text) >>= assertLeft Denied
            inspectWith owner >>= (@?= Right (LinkList instant []))
            revokeWith owner rootIdentifier >>= (@?= Left Denied)
            listWith owner >>= assertSame (Right [revised articleFixture])
        , testCase "a holder fills a collection up to 900 links, and its owner up to 1,000" . withCollections $ \directory host -> do
            let path = collectionFile directory collection
                drawing byte = Holder host{hostRandomBytes = \count -> pure (ByteString.replicate count byte)}
                holder = flip drawing zeroToken
                owner = flip drawing goldenToken
                inserted grant = requireRight =<< withFileAt path (\connection -> insertGrant connection collection grant)
            inserted (StoredGrant (GrantSnapshot childIdentifier (Just rootIdentifier) (WholeCollection collection) (Set.singleton Delegate) (Just deadline) 1 Nothing Nothing) zeroDigest Nothing)
            request <- LinkRequest Set.empty LinkToCollection <$> requireRight (mkLifetime 1) <*> pure Nothing <*> pure False <*> pure Nothing
            let assertIssued bearer =
                    issueWith bearer request >>= requireRight >>= \case
                        Issued _ -> pure ()
                        _ -> assertFailure "no link was issued"

            -- With the owner link and the one of the holder, these are 899.
            addLinks path 897
            assertIssued (holder 1)
            issueWith (holder 2) request >>= assertSame (Right LinkLimitReached)
            assertIssued (owner 3)
            addLinks path 98
            assertIssued (owner 4)
            issueWith (owner 5) request >>= assertSame (Right LinkLimitReached)
        , testCase "a deletion reaches only the collection of its bearer and can be repeated" . withCollections $ \directory host -> do
            createCollection (collectionFile directory otherCollection) otherCollection (ownerFixture otherCollection otherDigest) [articleFixture]
            let owner = Holder host goldenToken
                other = Holder host otherToken

            deleteWith owner articleIdentifier >>= (@?= Right ())
            deleteWith owner articleIdentifier >>= (@?= Right ())
            listWith owner >>= assertSame (Right [])
            listWith other >>= assertSame (Right [revised articleFixture])
        , testCase "the owner deletes the collection of its bearer and no other" . withCollections $ \directory host -> do
            createCollection (collectionFile directory otherCollection) otherCollection (ownerFixture otherCollection otherDigest) [articleFixture]
            other <- ByteString.readFile (collectionFile directory otherCollection)
            files <- listDirectory directory
            let owner = Holder host goldenToken

            deleteCollectionWith owner >>= (@?= Right ())
            deleteCollectionWith owner >>= (@?= Left Denied)
            listWith owner >>= assertLeft Denied
            listDirectory directory >>= (@?= files)
            ByteString.readFile (collectionFile directory otherCollection) >>= assertSame other
        , testCase "the presented grant is described and its collection named" . withCollections $ \_ host -> do
            let owner = Holder host goldenToken
            withPresented owner (describeGrant . presentedGrant) >>= (@?= Right (UsableGrant (DescribedGrant instant ownerSummary)))
            withPresented owner (pure . presentedCollection) >>= (@?= collection)
        , testCase "a missing collection is denied, or a fault if its directory isn’t in its place, without creating a file" . withCollections $ \directory host -> do
            let stored = storedArticle articleFixture
            before <- listDirectory directory

            forM_ [(True, Denied), (False, Fault Unavailable)] $ \(inPlace, failure) -> do
                let holder = Holder host{hostInPlace = pure inPlace}
                    other = holder otherToken
                listWith (holder goldenToken) >>= assertSame (Right [revised articleFixture])
                withPresented other (describeGrant . presentedGrant) >>= (@?= Left failure)
                listWith other >>= assertLeft failure
                previewWith other (articleUrl stored) >>= (@?= Left failure)
                addWith other (articleUrl stored) (articleTitle stored) >>= (@?= Left failure)
                issueWith other readRequest >>= assertLeft failure
                inspectWith other >>= assertLeft failure
                revokeWith other childIdentifier >>= assertLeft failure
                value <- offerWith other
                openWith other value >>= (@?= Left failure)
                openedWith other value >>= (@?= Left failure)
                changeWith other articleIdentifier (articleTitle stored) (Revision 0) >>= assertLeft (OperationFailed failure)
                deleteWith other articleIdentifier >>= (@?= Left failure)
                deleteCollectionWith other >>= (@?= Left failure)
            listDirectory directory >>= (@?= before)
        , testCase "a symlinked collection file is a fault, not a denial" . withHostDirectory $ \directory host -> do
            let target = directory </> "target.sqlite"
            createCollection target collection (ownerFixture collection goldenDigest) [articleFixture]
            createSymbolicLink target (collectionFile directory collection)
            let owner = Holder host goldenToken

            listWith owner >>= assertLeft (Fault Unavailable)
        , testCase "a read-only bearer can neither add nor change nor delete an article, nor issue, open, list, or revoke links, nor delete the collection" . withCollections $ \directory host -> do
            addDelegatedReader (collectionFile directory collection)
            let reader = Holder host zeroToken
                owner = Holder host goldenToken
            newTitle <- requireRight (mkTitle "Not allowed")
            url <- requireRight (parseWebUrl "https://example.com/not-allowed")

            previewWith reader url >>= (@?= Left Denied)
            addWith reader url newTitle >>= (@?= Left Denied)
            changeWith reader articleIdentifier newTitle (Revision 0) >>= assertLeft (OperationFailed Denied)
            markWith reader articleIdentifier Read (Revision 0) >>= assertLeft (OperationFailed Denied)
            deleteWith reader articleIdentifier >>= (@?= Left Denied)
            issueWith reader readRequest >>= assertLeft Denied
            offerWith reader >>= openWith reader >>= (@?= Left Denied)
            inspectWith reader >>= assertLeft Denied
            revokeWith reader childIdentifier >>= assertLeft Denied
            deleteCollectionWith reader >>= (@?= Left Denied)
            listWith owner >>= assertSame (Right [revised articleFixture])
        , testCase "a read-state change is listed afterwards and conflicts when repeated" . withCollections $ \_ host -> do
            let owner = Holder host goldenToken
                expected = revised (StoredArticle (setReadState Read (storedArticle articleFixture)) 1)
            markWith owner articleIdentifier Read (Revision 0) >>= assertSame (Right expected)
            markWith owner articleIdentifier Read (Revision 0) >>= assertLeft EditConflict
            listWith owner >>= assertSame (Right [expected])
        , testCase "revoking an ancestor denies the next call" . withCollections $ \directory host -> do
            let path = collectionFile directory collection
            addDelegatedReader path
            let reader = Holder host zeroToken

            listWith reader >>= assertSame (Right [revised articleFixture])
            requireRight =<< withFileAt path revokeChild
            listWith reader >>= assertLeft Denied
        , testCase "expiry between calls through an advancing clock denies the later call" . withCollections $ \directory host -> do
            addDelegatedReader (collectionFile directory collection)
            now <- newIORef instant
            let reader = Holder host{hostClock = readIORef now} zeroToken

            listWith reader >>= assertSame (Right [revised articleFixture])
            writeIORef now afterDeadline
            listWith reader >>= assertLeft Denied
        , testCase "a malformed stored row is corruption" . withCollections $ \directory host -> do
            requireRight =<< withFileAt (collectionFile directory collection) (`SQL.execute_` "UPDATE article SET url = 'invalid'")
            let owner = Holder host goldenToken

            listWith owner >>= assertLeft (Fault Corrupt)
        , testCase "a held write lock is a retryable fault" . withCollections $ \directory host -> do
            let owner = Holder host goldenToken
            newTitle <- requireRight (mkTitle "Blocked")

            SQL.withConnection (collectionFile directory collection) $ \holder -> do
                SQL.execute_ holder "BEGIN IMMEDIATE"
                result <- await (changeWith owner articleIdentifier newTitle (Revision 0))
                assertLeft (OperationFailed (Fault Busy)) result
                SQL.execute_ holder "ROLLBACK"
            listWith owner >>= assertSame (Right [revised articleFixture])
        , testCase "an operation waits for the one of another link, while a further one with the same link is busy after a limited time" . withCollections $ \directory host -> do
            addDelegatedReader (collectionFile directory collection)
            newTitle <- requireRight (mkTitle "Changed first")
            turns <- newTurns 10 1
            entered <- newEmptyMVar
            release <- newEmptyMVar
            let shared = host{hostTurns = turns}
                slow = shared{hostClock = putMVar entered () >> readMVar release >> pure instant}

            bracket (forkIO (void (changeWith (Holder slow goldenToken) articleIdentifier newTitle (Revision 0)))) killThread $ \_ -> do
                await (takeMVar entered)
                await (listWith (Holder shared goldenToken)) >>= assertLeft (Fault Busy)
                blockedUntil (putMVar release ()) (listWith (Holder shared zeroToken)) >>= assertSame (Right [revised (retitled newTitle 1 articleFixture)])
        , testCase "with too many operations of its link, a request can’t start, while the later operations of others wait" . withCollections $ \_ host -> do
            newTitle <- requireRight (mkTitle "Changed first")
            turns <- newTurns 1 10000000
            entered <- newEmptyMVar
            release <- newEmptyMVar
            let owner = Holder host{hostTurns = turns} goldenToken
                slow = Holder host{hostTurns = turns, hostClock = putMVar entered () >> readMVar release >> pure instant} goldenToken

            bracket (forkIO (void (changeWith slow articleIdentifier newTitle (Revision 0)))) killThread $ \_ -> do
                await (takeMVar entered)
                bracket (replicateM 3 (forkIO (void (listWith owner)))) (mapM_ killThread) $ \others -> do
                    await (mapM_ awaitWaiting others)
                    await (withPresented owner (describeGrant . presentedGrant)) >>= assertLeft (Fault Busy)
                    blockedUntil (putMVar release ()) (listWith owner) >>= assertSame (Right [revised (retitled newTitle 1 articleFixture)])
        , testCase "each operation opens the current collection file" . withCollections $ \directory host -> do
            let owner = Holder host goldenToken
            replacementTitle <- requireRight (mkTitle "Replacement")
            let replacement = directory </> "replacement.tmp"

            listWith owner >>= assertSame (Right [revised articleFixture])
            createCollection replacement collection (ownerFixture collection goldenDigest) [retitled replacementTitle 3 articleFixture]
            renameFile replacement (collectionFile directory collection)
            listWith owner >>= assertSame (Right [revised (retitled replacementTitle 3 articleFixture)])
        , testCase "the clock and the generator of the host are sampled inside each transaction" . withCollections $ \directory host -> do
            let path = collectionFile directory collection
            newTitle <- requireRight (mkTitle "Sampled")
            url <- requireRight (parseWebUrl "https://example.com/sampled")

            samples <- newIORef []
            SQL.withConnection path $ \probe -> do
                let sample = sampleLock probe samples
                    sampled = host{hostClock = instant <$ sample, hostRandomBytes = \count -> sample >> fixedBytes count}
                    owner = Holder sampled goldenToken
                    value = OpeningValue (ByteString.replicate 32 7)
                listWith owner >>= assertSame (Right [revised articleFixture])
                changeWith owner articleIdentifier newTitle (Revision 0) >>= assertSame (Right (revised (retitled newTitle 1 articleFixture)))
                previewWith owner url >>= (@?= Right Accepted)
                addWith owner url newTitle >>= (@?= Right Accepted)
                sent <- Holder sampled . issuedBearer <$> (issueWith owner readRequest{requestedOneTime = True} >>= requireIssued)
                openWith sent value >>= assertBool "opening failed" . isRight
                openedWith sent value >>= assertBool "repeating the opening failed" . isRight
                inspectWith owner >>= assertBool "listing failed" . isRight
                revokeWith owner childIdentifier >>= (@?= Right ())
                deleteCollectionWith owner >>= (@?= Right ())

            observed <- readIORef samples
            length observed @?= 13
            assertBool "a sample occurred outside a transaction" (and observed)
        ]

------------------------------------------------------------------------
-- Presented bearers
------------------------------------------------------------------------

presentedTests :: TestTree
presentedTests =
    testGroup
        "Presented bearers"
        [ testCase "a created owner bearer reads its collection" . withHostDirectory $ \_ host -> do
            owner <- requireRight =<< Create.createCollection getEntropy (hostDirectory host)
            listWith (Holder host (renderBearer owner)) >>= assertSame (Right [])
        , testCase "malformed and oversized text yields no capabilities" . withHostDirectory $ \path host -> do
            forM_ ["", "v2.", Text.dropEnd 1 goldenToken, goldenToken <> "A", Text.replicate 1000000 "A"] $ \text -> do
                rejected <- runEff $ \io ->
                    withHost io host $ \collections -> pure (isNothing (present collections text))
                assertBool (show (Text.take 80 text)) rejected
            listDirectory path >>= (@?= [])
        ]

------------------------------------------------------------------------
-- Application functions
------------------------------------------------------------------------

applicationTests :: TestTree
applicationTests =
    testGroup
        "Application functions"
        [ testCase "a read and title change at the returned revision runs with the presented capabilities" . withCollections $ \_ host -> do
            let owner = Holder host goldenToken
            newTitle <- requireRight (mkTitle "Retitled")
            let expected = revised (retitled newTitle 1 articleFixture)

            retitleWith owner articleIdentifier newTitle >>= assertSame (Right expected)
            listWith owner >>= assertSame (Right [expected])
        , testCase "a missing article stops before the title change" . withCollections $ \_ host -> do
            let owner = Holder host goldenToken
            missing <- requireRight (parseArticleId "123e4567-e89b-42d3-a456-426614174099")

            retitleWith owner missing (articleTitle (storedArticle articleFixture)) >>= assertLeft NothingToRetitle
        , testCase "a read-only route runs with only the reader under an owner bearer" . withCollections $ \_ host -> do
            let owner = Holder host goldenToken
            withPresented owner (readOnlyRoute . presentedReader) >>= assertSame (Right [articleTitle (storedArticle articleFixture)])
        ]

-- | A route that receives only the reader can’t write, whatever the bearer permits.
readOnlyRoute :: (e <: es) => ArticleReader e -> Eff es (Either Failure [Title])
readOnlyRoute reader = fmap (map (articleTitle . revisedValue) . listingArticles) <$> listArticles reader (unlimited Everything 1) Nothing

data RetitleFailure = ReadFailed Failure | NothingToRetitle | EditFailed EditFailure
    deriving stock (Eq, Show)

-- | Shaped like an application function, which receives only a reader and a writer.
retitleArticle :: (e1 <: es, e2 <: es) => ArticleReader e1 -> ArticleWriter e2 -> ArticleId -> Title -> Eff es (Either RetitleFailure (Revised Article))
retitleArticle reader writer identifier title = do
    stored <- readArticle reader identifier
    case stored of
        Left failure -> pure (Left (ReadFailed failure))
        Right Nothing -> pure (Left NothingToRetitle)
        Right (Just (Revised _ current)) -> first EditFailed <$> editArticle writer identifier (NewTitle title :| []) current

retitleWith :: Holder -> ArticleId -> Title -> IO (Either RetitleFailure (Revised Article))
retitleWith holder identifier title = withPresented holder $ \presented ->
    retitleArticle (presentedReader presented) (presentedWriter presented) identifier title

------------------------------------------------------------------------
-- Cleanup
------------------------------------------------------------------------

cleanupTests :: TestTree
cleanupTests =
    testGroup
        "Cleanup"
        [ testCase "an exception from the clock propagates after rollback" . withCollections $ \directory host -> do
            newTitle <- requireRight (mkTitle "Never stored")
            let failing = Holder host{hostClock = throwIO CallbackFailure} goldenToken

            result <- try @CallbackFailure (changeWith failing articleIdentifier newTitle (Revision 0))
            case result of
                Left exception -> exception @?= CallbackFailure
                Right _ -> assertFailure "exception was swallowed"
            assertUnchangedAndReleased directory host
        , testCase "cancellation inside a write transaction propagates after rollback" . withCollections $ \directory host -> do
            newTitle <- requireRight (mkTitle "Never stored")
            entered <- newEmptyMVar
            blocked <- newEmptyMVar @()
            finished <- newEmptyMVar
            let blocking = Holder host{hostClock = putMVar entered () >> takeMVar blocked >> pure instant} goldenToken
                action = changeWith blocking articleIdentifier newTitle (Revision 0)

            bracket (forkFinally action (putMVar finished)) killThread $ \thread -> do
                await (takeMVar entered)
                killThread thread

                outcome <- await (takeMVar finished)
                case outcome of
                    Left exception -> fromException exception @?= Just ThreadKilled
                    Right _ -> assertFailure "cancellation was swallowed"
            assertUnchangedAndReleased directory host
        ]

-- | The article is unchanged, and another connection can take the write lock.
assertUnchangedAndReleased :: FilePath -> CollectionHost -> Assertion
assertUnchangedAndReleased directory host = do
    let owner = Holder host goldenToken
    listWith owner >>= assertSame (Right [revised articleFixture])
    released <- withFileAt (collectionFile directory collection) $ \other ->
        bracket_ (SQL.execute_ other "BEGIN EXCLUSIVE") (SQL.execute_ other "ROLLBACK") (pure ())
    requireRight released

------------------------------------------------------------------------
-- Presentation fixtures
------------------------------------------------------------------------

readWith :: Holder -> ArticleId -> IO (Either Failure (Maybe (Revised Article)))
readWith holder identifier = withPresented holder $ \presented -> readArticle (presentedReader presented) identifier

listWith :: Holder -> IO (Either Failure [Revised Article])
listWith holder = withPresented holder $ \presented ->
    fmap listingArticles <$> listArticles (presentedReader presented) (unlimited Everything 1) Nothing

previewWith :: Holder -> WebUrl -> IO (Either Failure AddResult)
previewWith holder url = withPresented holder $ \presented -> previewAddition (presentedWriter presented) url

addWith :: Holder -> WebUrl -> Title -> IO (Either Failure AddResult)
addWith holder url title = withPresented holder $ \presented -> addArticle (presentedWriter presented) url title

changeWith :: Holder -> ArticleId -> Title -> Revision -> IO (Either EditFailure (Revised Article))
changeWith holder identifier title expected = withPresented holder $ \presented ->
    editArticle (presentedWriter presented) identifier (NewTitle title :| []) expected

markWith :: Holder -> ArticleId -> ArticleState -> Revision -> IO (Either EditFailure (Revised Article))
markWith holder identifier state expected = withPresented holder $ \presented ->
    changeReadState (presentedWriter presented) identifier state expected

deleteWith :: Holder -> ArticleId -> IO (Either Failure ())
deleteWith holder identifier = withPresented holder $ \presented -> deleteArticle (presentedWriter presented) identifier

issueWith :: Holder -> LinkRequest -> IO (Either Failure IssueResult)
issueWith holder request = withPresented holder $ \presented -> issueLink (presentedIssuer presented) request

offerWith :: Holder -> IO OpeningValue
offerWith holder = withPresented holder $ \presented -> offerOpening (presentedOfferer presented)

openWith, openedWith :: Holder -> OpeningValue -> IO (Either Failure Text.Text)
openWith holder value = withPresented holder $ \presented -> openLink (presentedOpener presented) value
openedWith holder value = withPresented holder $ \presented -> openedLink (presentedOpener presented) value

inspectWith :: Holder -> IO (Either Failure LinkList)
inspectWith holder = withPresented holder $ \presented -> listLinks (presentedInspector presented)

revokeWith :: Holder -> CapabilityId -> IO (Either Failure ())
revokeWith holder identifier = withPresented holder $ \presented -> revokeLink (presentedRevoker presented) identifier

deleteCollectionWith :: Holder -> IO (Either Failure ())
deleteCollectionWith holder = withPresented holder $ \presented -> deleteCollection (presentedDeleter presented)

assertRevision :: Integer -> Either EditFailure (Revised Article) -> Assertion
assertRevision expected result = fmap revision result @?= Right (Revision expected)

withHostDirectory :: (FilePath -> CollectionHost -> IO a) -> IO a
withHostDirectory use = withDirectory $ \directory root -> hostAt instant root >>= use directory

-- | Like 'withHostDirectory', but with collection A, its owner grant, and one article.
withCollections :: (FilePath -> CollectionHost -> IO a) -> IO a
withCollections use = withHostDirectory $ \directory host -> do
    createCollection (collectionFile directory collection) collection (ownerFixture collection goldenDigest) [articleFixture]
    use directory host

createCollection :: FilePath -> CollectionId -> StoredGrant -> [StoredArticle] -> IO ()
createCollection path owner grant articles = do
    writeFile path ""
    created <- withFileAt path $ \connection -> do
        createSchema connection owner
        insertGrant connection owner grant
        mapM_ (insertArticle connection) articles
    requireRight created

-- | Delegate read-only access from the owner through a child to the grandchild bearer for 'zeroToken'.
addDelegatedReader :: FilePath -> IO ()
addDelegatedReader path = do
    grandchild <- requireRight (parseCapabilityId "123e4567-e89b-42d3-a456-426614174005")
    let delegated identifier parent permissions depth digest = StoredGrant (GrantSnapshot identifier (Just parent) (WholeCollection collection) (Set.fromList permissions) (Just deadline) depth Nothing Nothing) digest Nothing
    inserted <- withFileAt path $ \connection -> do
        insertGrant connection collection (delegated childIdentifier rootIdentifier [ReadArticles, Delegate] 1 (ByteString.replicate 32 2))
        insertGrant connection collection (delegated grandchild childIdentifier [ReadArticles] 2 zeroDigest)
    requireRight inserted

-- | Add links without permissions below the owner link, in one transaction.
addLinks :: FilePath -> Int -> IO ()
addLinks path count = do
    parent <- requireRight (toCapabilityBytes rootIdentifier)
    requireRight =<< withFileAt path (\connection -> SQL.execute connection statement (count, parent))
  where
    statement = "WITH RECURSIVE number(value) AS (SELECT 1 UNION ALL SELECT value + 1 FROM number WHERE value < ?) INSERT INTO capability (id, token_hash, parent_id, expires_at, depth) SELECT randomblob(16), randomblob(32), ?, 0, 1 FROM number"

revokeChild :: Connection -> IO ()
revokeChild connection = SQL.execute connection "DELETE FROM capability WHERE id = ?" . Only =<< requireRight (toCapabilityBytes childIdentifier)

-- | Record whether another connection is locked out, which holds while a transaction has read the collection.
sampleLock :: Connection -> IORef [Bool] -> IO ()
sampleLock probe samples = do
    attempt <- try @SQLError (SQL.execute_ probe "BEGIN EXCLUSIVE")
    locked <- case attempt of
        Left err -> pure (sqlError err == SQLite.ErrorBusy)
        Right () -> False <$ SQL.execute_ probe "ROLLBACK"
    modifyIORef' samples (locked :)

retitled :: Title -> Integer -> StoredArticle -> StoredArticle
retitled title number stored = StoredArticle (rename title (storedArticle stored)) number

ownerSummary :: GrantSummary
ownerSummary = GrantSummary (Set.fromList [minBound .. maxBound]) (WholeCollection collection) Nothing (Set.fromList [minBound .. maxBound]) Nothing

afterDeadline :: UTCTime
afterDeadline = fromTimestamp 2000001
