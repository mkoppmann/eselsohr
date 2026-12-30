{- |
Module      : RuntimeTests
Description : Presented bearer, capability, and result translation tests

The tests present bearers for real collection files to hosts with controlled clocks and random generators.
The clock of the host runs inside the transaction, where cleanup tests throw and cancel.
-}
module RuntimeTests (runtimeTests) where

import Bluefin.IO (runEff)
import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Exception (bracket, bracket_, throw, throwIO, try)
import Control.Monad (forM_, replicateM, void, (>=>))
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (addUTCTime, nominalDay)
import Database (withConnection)
import Eselsohr.Article (Article (..), ArticleState (..), Change (..), Title, mkTitle, newArticle, rename, setReadState)
import Eselsohr.BookmarkFile (Bookmark (..))
import Eselsohr.Capability
import Eselsohr.Id
import Eselsohr.Link (LinkRequest (..), OpeningValue (..), mkLifetime, mkLinkName, renderLinkName)
import Eselsohr.Listing (Filter (..), Listing (..), unlimited)
import Eselsohr.SQLite (Connection, DatabaseError (..))
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store
import Eselsohr.Store.Runtime
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.Runtime.Result
import Eselsohr.Store.Runtime.Turns (newTurns)
import Eselsohr.Store.SQLite.Articles (StoreError (..))
import Eselsohr.Store.SQLite.Bearer (bearerHash, renderBearer)
import Eselsohr.Store.SQLite.Codec (StoredArticle (..), StoredGrant (..), toCapabilityBytes)
import Eselsohr.Store.SQLite.Open (OpenError)
import Eselsohr.Store.SQLite.Open qualified as Open
import Eselsohr.WebUrl (WebUrl, parseWebUrl)
import LinkTree
import SqliteFixtures
import System.Directory (listDirectory, renameFile)
import System.FilePath ((</>))
import System.Posix.Files (createSymbolicLink)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

runtimeTests :: TestTree
runtimeTests = testGroup "Store runtime" [translationTests, operationTests, presentedTests, cleanupTests]

------------------------------------------------------------------------
-- Result translation
------------------------------------------------------------------------

translationTests :: TestTree
translationTests =
    testGroup
        "Result translation"
        [ testCase "opening errors become denials or faults" . forM_ openingRows $ \(err, expected) -> do
            operationResult @AddResult (Left err) @?= Left expected
        , testCase "operation errors become denials or faults" . forM_ operationRows $ \(err, expected) ->
            operationResult @AddResult (Right (Left err)) @?= Left expected
        , testCase "values pass through unchanged" $
            operationResult (Right (Right ownerSummary)) @?= Right ownerSummary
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

operationRows :: [(StoreError, Failure)]
operationRows =
    [ (StoreDenied, Denied)
    , (StoreBusy, Fault Busy)
    , (StoreCorrupt, Fault Corrupt)
    , (StoreFault, Fault Unavailable)
    , (StoreUnconfirmed, Fault Unavailable)
    , (StoreTransactionActive, Fault Unavailable)
    ]

------------------------------------------------------------------------
-- Operations
------------------------------------------------------------------------

operationTests :: TestTree
operationTests =
    testGroup
        "Operations"
        [ testCase "operations act only on the bearer's collection" . withCollection $ \directory host -> do
            otherTitle <- requireRight (mkTitle "Other collection")
            createCollection (collectionFile directory otherCollection) otherCollection [retitled otherTitle 0 articleFixture]
            let owner = visitor host 1
                other = Visitor host elsewhere
            newTitle <- requireRight (mkTitle "Changed in A")

            changeWith owner articleIdentifier newTitle (Revision 0) >>= (@?= Right Edited)
            listWith owner >>= assertSame (Right [revised (retitled newTitle 1 articleFixture)])
            readWith other articleIdentifier >>= assertSame (Right (Just (revised (retitled otherTitle 0 articleFixture))))
        , testCase "an addition has the time and the identifier that the host supplies" . withCollection $ \_ host -> do
            let owner = visitor host 1
            let generated = valid (parseArticleId "20212223-2425-4627-a829-2a2b2c2d2e2f")
            url <- requireRight (parseWebUrl "https://example.com/added")
            title <- requireRight (mkTitle "Added")

            addWith owner url title >>= (@?= Right Accepted)
            readWith owner generated >>= assertSame (Right (Just (Revised (newArticle generated title url instant) (Revision 0))))
        , testCase "an addition and its preview respect the quota of the host" . withCollection $ \_ host -> do
            let holder limit = visitor host{hostQuota = limit} 1
                add limit = addWith (holder limit) (articleUrl stored) (articleTitle stored)
                preview limit = previewWith (holder limit) (articleUrl stored)
                stored = storedArticle articleFixture
            forM_ [preview, add] $ \attempt -> do
                attempt 1 >>= (@?= Right CollectionFull)
                attempt 2 >>= (@?= Right AlreadyStored)
        , testCase "an import has the time, the identifiers, and the quota of the host, and an export returns what it added" . withCollection $ \_ host -> do
            let owner = visitor host 1
                generated = valid (parseArticleId "20212223-2425-4627-a829-2a2b2c2d2e2f")
            importWith (visitor host{hostQuota = 1} 1) [newBookmark] >>= (@?= Right (Left (1, 0)))
            importWith owner [newBookmark] >>= (@?= Right (Right 1))
            exportWith owner >>= assertSame (Right [newArticle generated (bookmarkTitle newBookmark) newUrl instant, storedArticle articleFixture])
        , testCase "every bookmark is evaluated before an import waits for the collection" . withCollection $ \_ host -> do
            let importing bookmark = importWith (Visitor host elsewhere) [newBookmark, bookmark]
            importing newBookmark >>= (@?= Left Denied)
            forM_ [throw CallbackFailure, newBookmark{bookmarkUrl = throw CallbackFailure}] $ \unread ->
                try (importing unread) >>= (@?= Left CallbackFailure)
        , testCase "a lowered quota keeps every article available until enough are deleted" . withCollection $ \_ host -> do
            let owner = visitor host 1
                limited = visitor host{hostQuota = 1} 1
            let second = valid (parseArticleId "20212223-2425-4627-a829-2a2b2c2d2e2f")
            url <- requireRight (parseWebUrl "https://example.com/second")
            title <- requireRight (mkTitle "Second")
            addWith owner url title >>= (@?= Right Accepted)

            addWith limited url title >>= (@?= Right CollectionFull)
            listWith limited >>= (@?= Right 2) . fmap length
            changeWith limited articleIdentifier title (Revision 0) >>= (@?= Right Edited)
            markWith limited articleIdentifier Read (Revision 1) >>= (@?= Right Edited)

            deleteWith limited articleIdentifier >>= (@?= Right ())
            addWith limited url title >>= (@?= Right CollectionFull)
            deleteWith limited second >>= (@?= Right ())
            addWith limited url title >>= (@?= Right Accepted)
        , testCase "an issued link is presented like any other" . withCollection $ \_ host -> do
            let stored = storedArticle articleFixture
                grant = GrantSummary (Set.singleton ReadArticles) (OneArticle articleIdentifier) (Just (addUTCTime nominalDay instant)) Set.empty Nothing
            let request = LinkRequest (Set.singleton ReadArticles) (OneArticle articleIdentifier) (valid (mkLifetime 1)) Nothing False Nothing
            issued <- issueWith (visitor host 1) request >>= requireRight
            text <- case issued of
                Issued (IssuedLink text issued' described) -> text <$ ((issued', described) @?= (instant, grant))
                _ -> assertFailure "no link was issued"

            let reader = Visitor host text
            withPresented reader (describeGrant . presentedGrant) >>= (@?= Right (UsableGrant (DescribedGrant instant grant)))
            withPresented reader (pure . presentedCollection) >>= (@?= collection)
            readWith reader articleIdentifier >>= assertSame (Right (Just (revised articleFixture)))
            readWith reader otherIdentifier >>= assertLeft Denied
            listWith reader >>= assertLeft Denied
            addWith reader (articleUrl stored) (articleTitle stored) >>= (@?= Left Denied)
            issueWith reader request >>= assertLeft Denied
            readWith (Visitor host{hostClock = pure (addUTCTime nominalDay instant)} text) articleIdentifier >>= assertLeft Denied
        , testCase "a one-time link is opened with a value from the generator of the host" . withCollection $ \_ host -> do
            randomBytes <- ascendingBytes 0x20
            let owner = visitor host{hostRandomBytes = randomBytes} 1
            sent <- Visitor (host{hostRandomBytes = randomBytes}) . issuedBearer <$> (issueWith owner readRequest{requestedOneTime = True} >>= requireIssued)
            value <- offerWith sent
            other <- offerWith sent
            map openingBytes [value, other] @?= [ByteString.pack [0x50 .. 0x6f], ByteString.pack [0x70 .. 0x8f]]
            openedWith sent value >>= (@?= Left Denied)
            listWith sent >>= assertLeft Denied

            opened <- openWith sent value >>= requireRight
            listWith (Visitor host opened) >>= assertSame (Right [revised articleFixture])
            listWith sent >>= assertLeft Denied
            openWith sent value >>= (@?= Left Denied)
            openedWith sent value >>= (@?= Right opened)
            openedWith sent other >>= (@?= Left Denied)
        , testCase "an issued link is listed for the owner, and its holder sees no other link" . withCollection $ \_ host -> do
            let owner = visitor host 1
                permissions = Set.fromList [Delegate, InspectLinks]
            let request = LinkRequest permissions WholeCollection (valid (mkLifetime 1)) (Just (valid (mkLinkName "Phone"))) False Nothing
            text <- issuedBearer <$> (issueWith owner request >>= requireIssued)

            listed <- inspectWith owner >>= requireRight
            listedAt listed @?= instant
            map (map (\link -> (renderLinkName <$> linkName link, linkPermissions link, linkTarget link, linkExpiresAt link)) . toList) (listedLinks listed) @?= [[(Just "Phone", permissions, EveryArticle, addUTCTime nominalDay instant)]]
            inspectWith (Visitor host text) >>= (@?= Right (LinkList instant []))
        , testCase "a revoked link is denied like an unknown one, and revoking it can be repeated" . withCollection $ \_ host -> do
            let owner = visitor host 1
            text <- issuedBearer <$> (issueWith owner readRequest >>= requireIssued)
            identifiers <- map linkId . concatMap toList . listedLinks <$> (inspectWith owner >>= requireRight)
            listWith (Visitor host text) >>= assertSame (Right [revised articleFixture])

            forM_ (identifiers <> identifiers) $ revokeWith owner >=> (@?= Right ())
            listWith (Visitor host text) >>= assertLeft Denied
            inspectWith owner >>= (@?= Right (LinkList instant []))
            revokeWith owner (identifierOf 1) >>= (@?= Left Denied)
            listWith owner >>= assertSame (Right [revised articleFixture])
        , testCase "a holder fills a collection up to 900 links, and its owner up to 1,000" . withCollection $ \directory host -> do
            let path = collectionFile directory collection
                drawing number byte = visitor host{hostRandomBytes = \count -> pure (ByteString.replicate count byte)} number
                holder = drawing 2
                owner = drawing 1
            requireRight =<< withFileAt path (`insertGrant` grantBelow 1 2 (Set.singleton Delegate) WholeCollection 90 Nothing)
            let request = LinkRequest Set.empty WholeCollection (valid (mkLifetime 1)) Nothing False Nothing
            let assertIssued bearer =
                    issueWith bearer request >>= requireRight >>= \case
                        Issued _ -> pure ()
                        _ -> assertFailure "no link was issued"

            -- With the owner link and the one of the holder, these are 899.
            addLinks path 897
            assertIssued (holder 0x11)
            issueWith (holder 0x12) request >>= assertSame (Right LinkLimitReached)
            assertIssued (owner 0x13)
            addLinks path 98
            assertIssued (owner 0x14)
            issueWith (owner 0x15) request >>= assertSame (Right LinkLimitReached)
        , testCase "a deletion reaches only the collection of its bearer and can be repeated" . withCollection $ \directory host -> do
            createCollection (collectionFile directory otherCollection) otherCollection [articleFixture]
            let owner = visitor host 1
                other = Visitor host elsewhere

            deleteWith owner articleIdentifier >>= (@?= Right ())
            deleteWith owner articleIdentifier >>= (@?= Right ())
            listWith owner >>= assertSame (Right [])
            listWith other >>= assertSame (Right [revised articleFixture])
        , testCase "the owner deletes the collection of its bearer and no other" . withCollection $ \directory host -> do
            createCollection (collectionFile directory otherCollection) otherCollection [articleFixture]
            other <- ByteString.readFile (collectionFile directory otherCollection)
            files <- listDirectory directory
            let owner = visitor host 1

            deleteCollectionWith owner >>= (@?= Right ())
            deleteCollectionWith owner >>= (@?= Left Denied)
            listWith owner >>= assertLeft Denied
            listDirectory directory >>= (@?= files)
            ByteString.readFile (collectionFile directory otherCollection) >>= assertSame other
        , testCase "the presented grant is described and its collection named" . withCollection $ \_ host -> do
            let owner = visitor host 1
            withPresented owner (describeGrant . presentedGrant) >>= (@?= Right (UsableGrant (DescribedGrant instant ownerSummary)))
            withPresented owner (pure . presentedCollection) >>= (@?= collection)
        , testCase "a missing collection is denied, or a fault if its directory isn’t in its place, without creating a file" . withCollection $ \directory host -> do
            let stored = storedArticle articleFixture
            before <- listDirectory directory

            forM_ [(True, Denied), (False, Fault Unavailable)] $ \(inPlace, failure) -> do
                let owner = visitor host{hostInPlace = pure inPlace} 1
                    other = Visitor host{hostInPlace = pure inPlace} elsewhere
                listWith owner >>= assertSame (Right [revised articleFixture])
                withPresented other (describeGrant . presentedGrant) >>= (@?= Left failure)
                listWith other >>= assertLeft failure
                previewWith other (articleUrl stored) >>= (@?= Left failure)
                addWith other (articleUrl stored) (articleTitle stored) >>= (@?= Left failure)
                exportWith other >>= assertLeft failure
                importWith other [newBookmark] >>= (@?= Left failure)
                issueWith other readRequest >>= assertLeft failure
                inspectWith other >>= assertLeft failure
                revokeWith other (identifierOf 2) >>= assertLeft failure
                value <- offerWith other
                openWith other value >>= (@?= Left failure)
                openedWith other value >>= (@?= Left failure)
                changeWith other articleIdentifier (articleTitle stored) (Revision 0) >>= (@?= Left failure)
                deleteWith other articleIdentifier >>= (@?= Left failure)
                deleteCollectionWith other >>= (@?= Left failure)
            listDirectory directory >>= (@?= before)
        , testCase "a symlinked collection file is a fault, not a denial" . withHostDirectory $ \directory host -> do
            let target = directory </> "target.sqlite"
            createCollection target collection [articleFixture]
            createSymbolicLink target (collectionFile directory collection)
            let owner = visitor host 1

            listWith owner >>= assertLeft (Fault Unavailable)
        , testCase "a read-only bearer can neither add nor import nor change nor delete an article, nor issue, open, list, or revoke links, nor delete the collection" . withCollection $ \directory host -> do
            addDelegatedReader (collectionFile directory collection)
            let reader = visitor host 3
                owner = visitor host 1
            newTitle <- requireRight (mkTitle "Not allowed")
            url <- requireRight (parseWebUrl "https://example.com/not-allowed")

            previewWith reader url >>= (@?= Left Denied)
            addWith reader url newTitle >>= (@?= Left Denied)
            importWith reader [newBookmark] >>= (@?= Left Denied)
            changeWith reader articleIdentifier newTitle (Revision 0) >>= (@?= Left Denied)
            markWith reader articleIdentifier Read (Revision 0) >>= (@?= Left Denied)
            deleteWith reader articleIdentifier >>= (@?= Left Denied)
            issueWith reader readRequest >>= assertLeft Denied
            offerWith reader >>= openWith reader >>= (@?= Left Denied)
            inspectWith reader >>= assertLeft Denied
            -- A link that may revoke would get a success for a missing one.
            revokeWith reader (identifierOf 8) >>= assertLeft Denied
            deleteCollectionWith reader >>= (@?= Left Denied)
            listWith owner >>= assertSame (Right [revised articleFixture])
        , testCase "a read-state change is listed afterwards and conflicts when repeated" . withCollection $ \_ host -> do
            let owner = visitor host 1
                expected = revised (StoredArticle (setReadState Read (storedArticle articleFixture)) 1)
            markWith owner articleIdentifier Read (Revision 0) >>= (@?= Right Edited)
            markWith owner articleIdentifier Read (Revision 0) >>= (@?= Right EditConflict)
            listWith owner >>= assertSame (Right [expected])
        , testCase "revoking an ancestor denies the next call" . withCollection $ \directory host -> do
            let path = collectionFile directory collection
            addDelegatedReader path
            let reader = visitor host 3

            listWith reader >>= assertSame (Right [revised articleFixture])
            revokeWith (visitor host 1) (identifierOf 2) >>= (@?= Right ())
            listWith reader >>= assertLeft Denied
        , testCase "expiry between calls through an advancing clock denies the later call" . withCollection $ \directory host -> do
            addDelegatedReader (collectionFile directory collection)
            now <- newIORef instant
            let reader = visitor host{hostClock = readIORef now} 3

            listWith reader >>= assertSame (Right [revised articleFixture])
            writeIORef now (later 60)
            listWith reader >>= assertLeft Denied
        , testCase "a malformed stored row is corruption" . withCollection $ \directory host -> do
            requireRight =<< withFileAt (collectionFile directory collection) (`SQL.execute_` "UPDATE article SET url = 'invalid'")
            let owner = visitor host 1

            listWith owner >>= assertLeft (Fault Corrupt)
        , testCase "a held write lock is a retryable fault" . withCollection $ \directory host -> do
            let owner = visitor host 1
            newTitle <- requireRight (mkTitle "Blocked")

            withConnection (collectionFile directory collection) $ \holder -> do
                SQL.execute_ holder "BEGIN IMMEDIATE"
                result <- await (changeWith owner articleIdentifier newTitle (Revision 0))
                result @?= Left (Fault Busy)
                SQL.execute_ holder "ROLLBACK"
            listWith owner >>= assertSame (Right [revised articleFixture])
        , testCase "an operation waits for the one of another link, while a further one with the same link is busy after a limited time" . withCollection $ \directory host -> do
            addDelegatedReader (collectionFile directory collection)
            newTitle <- requireRight (mkTitle "Changed first")
            turns <- newTurns 10 1
            entered <- newEmptyMVar
            release <- newEmptyMVar
            let shared = host{hostTurns = turns}
                slow = shared{hostClock = putMVar entered () >> readMVar release >> pure instant}

            bracket (forkIO (void (changeWith (visitor slow 1) articleIdentifier newTitle (Revision 0)))) killThread $ \_ -> do
                await (takeMVar entered)
                await (listWith (visitor shared 1)) >>= assertLeft (Fault Busy)
                blockedUntil (putMVar release ()) (listWith (visitor shared 3)) >>= assertSame (Right [revised (retitled newTitle 1 articleFixture)])
        , testCase "with too many operations of its link, a request can’t start, while the later operations of others wait" . withCollection $ \_ host -> do
            newTitle <- requireRight (mkTitle "Changed first")
            turns <- newTurns 1 10000000
            entered <- newEmptyMVar
            release <- newEmptyMVar
            let owner = visitor host{hostTurns = turns} 1
                slow = visitor host{hostTurns = turns, hostClock = putMVar entered () >> readMVar release >> pure instant} 1

            bracket (forkIO (void (changeWith slow articleIdentifier newTitle (Revision 0)))) killThread $ \_ -> do
                await (takeMVar entered)
                bracket (replicateM 3 (forkIO (void (listWith owner)))) (mapM_ killThread) $ \others -> do
                    await (mapM_ awaitWaiting others)
                    await (withPresented owner (describeGrant . presentedGrant)) >>= assertLeft (Fault Busy)
                    blockedUntil (putMVar release ()) (listWith owner) >>= assertSame (Right [revised (retitled newTitle 1 articleFixture)])
        , testCase "each operation opens the current collection file" . withCollection $ \directory host -> do
            let owner = visitor host 1
            replacementTitle <- requireRight (mkTitle "Replacement")
            let replacement = directory </> "replacement.tmp"

            listWith owner >>= assertSame (Right [revised articleFixture])
            createCollection replacement collection [retitled replacementTitle 3 articleFixture]
            renameFile replacement (collectionFile directory collection)
            listWith owner >>= assertSame (Right [revised (retitled replacementTitle 3 articleFixture)])
        , testCase "each operation uses the clock once and inside its transaction, like the generator for a new article or link" . withCollection $ \directory host ->
            withConnection (collectionFile directory collection) $ \probe -> do
                samples <- newIORef []
                title <- requireRight (mkTitle "Sampled")
                url <- requireRight (parseWebUrl "https://example.com/sampled")
                let sampled = host{hostClock = instant <$ sampleLock probe samples, hostRandomBytes = \count -> sampleLock probe samples >> fixedBytes count}
                    owner = visitor sampled 1
                    value = OpeningValue (ByteString.replicate 32 7)
                link <- Visitor sampled . issuedBearer <$> (issueWith (visitor host{hostRandomBytes = pure . (`ByteString.replicate` 0x77)} 1) readRequest{requestedOneTime = True} >>= requireIssued)

                -- The numbers count the use of the clock and those of the generator.
                forM_
                    [ ("description", 1, void <$> withPresented owner (describeGrant . presentedGrant))
                    , ("article", 1, void <$> readWith owner articleIdentifier)
                    , ("list", 1, void <$> listWith owner)
                    , ("edit", 1, void <$> withPresented owner (\presented -> editArticle (presentedWriter presented) articleIdentifier (NewTitle title :| [NewReadState Read]) (Revision 0)))
                    , ("preview", 1, void <$> previewWith owner url)
                    , ("addition", 2, void <$> addWith owner url title)
                    , ("export", 1, void <$> exportWith owner)
                    , ("import", 1, void <$> importWith owner [newBookmark{bookmarkUrl = url}])
                    , ("issuance", 3, void <$> issueWith owner readRequest)
                    , ("opening", 1, void <$> openWith link value)
                    , ("repeated opening", 1, void <$> openedWith link value)
                    , ("links", 1, void <$> inspectWith owner)
                    , ("revocation", 1, revokeWith owner (identifierOf 2))
                    , ("article deletion", 1, deleteWith owner articleIdentifier)
                    , ("deletion of the collection", 1, deleteCollectionWith owner)
                    ]
                    $ \(name, uses, operation) -> do
                        writeIORef samples []
                        result <- operation
                        locked <- readIORef samples
                        (name :: String, result, locked) @?= (name, Right (), replicate uses True)
        ]

------------------------------------------------------------------------
-- Presented bearers
------------------------------------------------------------------------

presentedTests :: TestTree
presentedTests =
    testGroup
        "Presented bearers"
        [ testCase "malformed and oversized text yields no capabilities" . withHostDirectory $ \path host -> do
            forM_ ["", "v2.", Text.dropEnd 1 (tokenOf 1), tokenOf 1 <> "A", Text.replicate 1000000 "A"] $ \text -> do
                rejected <- runEff $ \io ->
                    withHost io host $ \collections -> pure (isNothing (present collections text))
                assertBool (show (Text.take 80 text)) rejected
            listDirectory path >>= (@?= [])
        ]

------------------------------------------------------------------------
-- Cleanup
------------------------------------------------------------------------

cleanupTests :: TestTree
cleanupTests =
    testGroup
        "Cleanup"
        [ testCase "an exception from the clock propagates after rollback" . withCollection $ \directory host -> do
            newTitle <- requireRight (mkTitle "Never stored")
            let failing = visitor host{hostClock = throwIO CallbackFailure} 1

            try (changeWith failing articleIdentifier newTitle (Revision 0)) >>= (@?= Left CallbackFailure)
            assertUnchangedAndReleased directory host
        , testCase "cancellation inside a write transaction propagates after rollback" . withCollection $ \directory host -> do
            newTitle <- requireRight (mkTitle "Never stored")
            cancelledInside (\clock -> changeWith (visitor host{hostClock = clock} 1) articleIdentifier newTitle (Revision 0))
            assertUnchangedAndReleased directory host
        ]

-- | The article is unchanged, and another connection can take the write lock.
assertUnchangedAndReleased :: FilePath -> CollectionHost -> Assertion
assertUnchangedAndReleased directory host = do
    let owner = visitor host 1
    listWith owner >>= assertSame (Right [revised articleFixture])
    released <- withFileAt (collectionFile directory collection) $ \other ->
        bracket_ (SQL.execute_ other "BEGIN EXCLUSIVE") (SQL.execute_ other "ROLLBACK") (pure ())
    requireRight released

------------------------------------------------------------------------
-- Presentation fixtures
------------------------------------------------------------------------

visitor :: CollectionHost -> Int -> Visitor
visitor host = Visitor host . tokenOf

-- | The bearer of a numbered link of 'collection'.
tokenOf :: Int -> Text.Text
tokenOf = renderBearer . bearerOf

-- | The bearer of the owner of 'otherCollection'.
elsewhere :: Text.Text
elsewhere = renderBearer (bearerIn otherCollection 1)

readWith :: Visitor -> ArticleId -> IO (Either Failure (Maybe (Revised Article)))
readWith holder identifier = withPresented holder $ \presented -> readArticle (presentedReader presented) identifier

listWith :: Visitor -> IO (Either Failure [Revised Article])
listWith holder = withPresented holder $ \presented ->
    fmap listingArticles <$> listArticles (presentedReader presented) (unlimited Everything 1) Nothing

previewWith :: Visitor -> WebUrl -> IO (Either Failure AddResult)
previewWith holder url = withPresented holder $ \presented -> previewAddition (presentedWriter presented) url

addWith :: Visitor -> WebUrl -> Title -> IO (Either Failure AddResult)
addWith holder url title = withPresented holder $ \presented -> addArticle (presentedWriter presented) url title

changeWith :: Visitor -> ArticleId -> Title -> Revision -> IO (Either Failure EditResult)
changeWith holder identifier title expected = withPresented holder $ \presented ->
    editArticle (presentedWriter presented) identifier (NewTitle title :| []) expected

markWith :: Visitor -> ArticleId -> ArticleState -> Revision -> IO (Either Failure EditResult)
markWith holder identifier state expected = withPresented holder $ \presented ->
    editArticle (presentedWriter presented) identifier (NewReadState state :| []) expected

exportWith :: Visitor -> IO (Either Failure [Article])
exportWith holder = withPresented holder $ \presented -> readAllArticles (presentedReader presented)

-- | The number of new articles, or both numbers if there aren’t enough places.
importWith :: Visitor -> [Bookmark] -> IO (Either Failure (Either (Int, Int) Int))
importWith holder bookmarks = fmap summarized <$> withPresented holder (\presented -> importBookmarks (presentedImporter presented) bookmarks)
  where
    summarized = \case
        Imported new -> Right (length new)
        NotEnoughPlaces new free -> Left (new, free)

deleteWith :: Visitor -> ArticleId -> IO (Either Failure ())
deleteWith holder identifier = withPresented holder $ \presented -> deleteArticle (presentedWriter presented) identifier

issueWith :: Visitor -> LinkRequest -> IO (Either Failure IssueResult)
issueWith holder request = withPresented holder $ \presented -> issueLink (presentedIssuer presented) request

offerWith :: Visitor -> IO OpeningValue
offerWith holder = withPresented holder $ \presented -> offerOpening (presentedOfferer presented)

openWith, openedWith :: Visitor -> OpeningValue -> IO (Either Failure Text.Text)
openWith holder value = withPresented holder $ \presented -> openLink (presentedOpener presented) value
openedWith holder value = withPresented holder $ \presented -> openedLink (presentedOpener presented) value

inspectWith :: Visitor -> IO (Either Failure LinkList)
inspectWith holder = withPresented holder $ \presented -> listLinks (presentedInspector presented)

revokeWith :: Visitor -> CapabilityId -> IO (Either Failure ())
revokeWith holder identifier = withPresented holder $ \presented -> revokeLink (presentedRevoker presented) identifier

deleteCollectionWith :: Visitor -> IO (Either Failure ())
deleteCollectionWith holder = withPresented holder $ \presented -> deleteCollection (presentedDeleter presented)

withHostDirectory :: (FilePath -> CollectionHost -> IO a) -> IO a
withHostDirectory use = withDirectory $ \directory root -> hostAt instant root >>= use directory

-- | Like 'withHostDirectory', but with 'collection', the link of its owner, and one article.
withCollection :: (FilePath -> CollectionHost -> IO a) -> IO a
withCollection use = withHostDirectory $ \directory host -> do
    createCollection (collectionFile directory collection) collection [articleFixture]
    use directory host

-- | Store a collection whose owner has the first of the numbered bearers, which is 'elsewhere' for 'otherCollection'.
createCollection :: FilePath -> CollectionId -> [StoredArticle] -> IO ()
createCollection path owner articles = do
    writeFile path ""
    created <- withFileAt path $ \connection -> do
        createSchema connection owner
        insertGrant connection ownerLink{storedTokenHash = bearerHash (bearerIn owner 1)}
        mapM_ (insertArticle connection) articles
    requireRight created

-- | Store link 3, which can only read, below link 2.
addDelegatedReader :: FilePath -> IO ()
addDelegatedReader path =
    withFileAt path (`insertGrants` [grantBelow 1 2 (Set.fromList [ReadArticles, Delegate]) WholeCollection 90 Nothing, grantBelow 2 3 (Set.singleton ReadArticles) WholeCollection 60 Nothing]) >>= requireRight

-- | Add links without permissions below the owner link, in one transaction.
addLinks :: FilePath -> Int -> IO ()
addLinks path count = requireRight =<< withFileAt path (\connection -> SQL.execute connection statement (count, toCapabilityBytes (identifierOf 1)))
  where
    statement = "WITH RECURSIVE number(value) AS (SELECT 1 UNION ALL SELECT value + 1 FROM number WHERE value < ?) INSERT INTO capability (id, token_hash, parent_id, expires_at, depth) SELECT randomblob(16), randomblob(32), ?, 0, 1 FROM number"

-- | Record whether another connection is locked out, which holds while a transaction has read the collection.
sampleLock :: Connection -> IORef [Bool] -> IO ()
sampleLock probe samples = do
    attempt <- try @DatabaseError (SQL.execute_ probe "BEGIN EXCLUSIVE")
    locked <- case attempt of
        Left err -> pure (errorKind err == SQL.Blocked)
        Right () -> False <$ SQL.execute_ probe "ROLLBACK"
    modifyIORef' samples (locked :)

retitled :: Title -> Integer -> StoredArticle -> StoredArticle
retitled title number stored = StoredArticle (rename title (storedArticle stored)) number

ownerSummary :: GrantSummary
ownerSummary = GrantSummary (Set.fromList [minBound .. maxBound]) WholeCollection Nothing (Set.fromList [minBound .. maxBound]) Nothing
