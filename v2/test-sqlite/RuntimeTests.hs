{- |
Module      : RuntimeTests
Description : Presented bearer, capability, and result translation tests

'runtimeTests' checks every row of the translation from opening errors and protected-operation results to the application-facing read and edit results.
Missing collections and denied bearers must become denials, and every other storage failure a fault.

Operation tests present bearers for real collection files in a temporary directory to hosts with controlled clocks and random generators.
They check that each operation acts only on the bearer's collection, reloads authority on every call, samples the clock inside its transaction, and opens the collection anew each time.
An addition also draws its identifier there, and the tests compare its time and identifier with those that the host supplies.
They also describe the presented grant and name its collection.
Presented-bearer tests check that 'present' accepts a created owner bearer and rejects malformed and oversized text.
'retitleArticle' is shaped like an application function: it receives only a reader and a writer, and the tests run it with the ones that the production code makes for a presented bearer.

Cleanup tests throw from and cancel at the clock of the host, while the write transaction holds the collection's write lock, and check that nothing changes, the lock is released, and the exception propagates.
-}
module RuntimeTests (runtimeTests) where

import BearerTests (goldenDigest, goldenToken, otherDigest, otherToken, zeroDigest, zeroToken)
import Bluefin.Eff (Eff, type (<:))
import Bluefin.IO (runEff)
import Control.Concurrent (forkFinally, killThread, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (AsyncException (..), bracket, bracket_, fromException, throwIO, try)
import Control.Monad (forM_)
import Crypto.Random (getRandomBytes)
import Data.Bifunctor (first)
import Data.ByteString qualified as ByteString
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection, Only (..), SQLError (..))
import Database.SQLite.Simple qualified as SQL
import Database.SQLite3 qualified as SQLite
import Eselsohr.Article (Article (..), ArticleState (..), Title, mkTitle, newArticle, rename, setReadState)
import Eselsohr.Capability
import Eselsohr.Id
import Eselsohr.Store
import Eselsohr.Store.Runtime
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.Runtime.Result
import Eselsohr.Store.SQLite.Articles (StoreError (..))
import Eselsohr.Store.SQLite.Bearer (renderBearer)
import Eselsohr.Store.SQLite.Codec (StoredArticle (..), StoredGrant (..), fromTimestamp, toCapabilityBytes)
import Eselsohr.Store.SQLite.Create qualified as Create
import Eselsohr.Store.SQLite.Open (CollectionDirectory, OpenError, mkCollectionDirectory, withExistingFile)
import Eselsohr.Store.SQLite.Open qualified as Open
import Eselsohr.Store.SQLite.Schema (initializeSchema)
import Eselsohr.WebUrl (parseWebUrl)
import SqliteFixtures
import System.Directory (listDirectory, renameFile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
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
        [ testCase "opening errors become denials or faults" . forM_ openingRows $ \(err, readExpected, editExpected) -> do
            assertLeft readExpected (readResult (Left err))
            describeResult (Left err) @?= Left readExpected
            assertLeft editExpected (editResult (Left err))
        , testCase "operation errors become denials, edit failures, or faults" . forM_ operationRows $ \(err, readExpected, editExpected) -> do
            assertLeft readExpected (readResult (Right (Left err)))
            describeResult (Right (Left err)) @?= Left readExpected
            assertLeft editExpected (editResult (Right (Left err)))
        , testCase "errors of additions and deletions become denials or faults" $ do
            forM_ openingRows $ \(err, _, editExpected) -> unrevisedResult @AddResult (Left err) @?= Left editExpected
            forM_ unrevisedRows $ \(err, expected) -> unrevisedResult @AddResult (Right (Left err)) @?= Left expected
            unrevisedResult (Right (Right AlreadyStored)) @?= Right AlreadyStored
        , testCase "a grant view passes through unchanged" $
            describeResult (Right (Right ownerView)) @?= Right ownerView
        , testCase "stored articles keep their revisions" $ do
            let stored = articleFixture{storedRevision = 7}
                expected = Revised (storedArticle stored) (Revision 7)
            assertSame (Right [expected]) (readResult (Right (Right [stored])))
            assertSame (Right expected) (editResult (Right (Right stored)))
        ]

openingRows :: [(OpenError, ReadFailure, EditFailure)]
openingRows =
    [ (Open.Missing, ReadDenied, EditDenied)
    , (Open.Busy, ReadFault Busy, EditFault Busy)
    , (Open.InvalidMetadata, ReadFault Corrupt, EditFault Corrupt)
    , (Open.Unavailable, ReadFault Unavailable, EditFault Unavailable)
    , (Open.UnsupportedSchema, ReadFault Unavailable, EditFault Unavailable)
    , (Open.DatabaseFault, ReadFault Unavailable, EditFault Unavailable)
    ]

-- Additions and deletions compare no revision and report no missing article, so those errors become faults.
unrevisedRows :: [(StoreError, EditFailure)]
unrevisedRows =
    [ (StoreDenied, EditDenied)
    , (StoreBusy, EditFault Busy)
    , (StoreCorrupt, EditFault Corrupt)
    , (StoreFault, EditFault Unavailable)
    , (StoreTransactionActive, EditFault Unavailable)
    , (StoreNotFound, EditFault Unavailable)
    , (StoreInvalidRevision, EditFault Unavailable)
    , (StoreConflict, EditFault Unavailable)
    , (StoreRevisionExhausted, EditFault Unavailable)
    ]

-- Reads cannot produce absence, revision, or conflict errors, so those become faults.
operationRows :: [(StoreError, ReadFailure, EditFailure)]
operationRows =
    [ (StoreDenied, ReadDenied, EditDenied)
    , (StoreNotFound, ReadFault Unavailable, EditNotFound)
    , (StoreInvalidRevision, ReadFault Unavailable, EditInvalidRevision)
    , (StoreConflict, ReadFault Unavailable, EditConflict)
    , (StoreRevisionExhausted, ReadFault Unavailable, EditRevisionExhausted)
    , (StoreBusy, ReadFault Busy, EditFault Busy)
    , (StoreCorrupt, ReadFault Corrupt, EditFault Corrupt)
    , (StoreFault, ReadFault Unavailable, EditFault Unavailable)
    , (StoreTransactionActive, ReadFault Unavailable, EditFault Unavailable)
    ]

------------------------------------------------------------------------
-- Operations
------------------------------------------------------------------------

operationTests :: TestTree
operationTests =
    testGroup
        "Operations"
        [ testCase "operations act only on the bearer's collection" . withCollections $ \directory root -> do
            otherTitle <- requireRight (mkTitle "Other collection")
            createCollection (collectionFile directory otherCollection) otherCollection (ownerGrant otherCollection otherDigest) [retitled otherTitle 0 articleFixture]
            let owner = holderOf root goldenToken
                other = holderOf root otherToken
            newTitle <- requireRight (mkTitle "Changed in A")

            changeWith owner articleIdentifier newTitle (Revision 0) >>= assertSame (Right (revised (retitled newTitle 1 articleFixture)))
            readWith owner AllArticles >>= assertSame (Right [revised (retitled newTitle 1 articleFixture)])
            readWith other (SingleArticle articleIdentifier) >>= assertSame (Right [revised (retitled otherTitle 0 articleFixture)])
        , testCase "an addition has the time and the identifier that the host supplies" . withCollections $ \_ root -> do
            let owner = holderOf root goldenToken
            generated <- requireRight (parseArticleId "f0f1f2f3-f4f5-46f7-b8f9-fafbfcfdfeff")
            url <- requireRight (parseWebUrl "https://example.com/added")
            title <- requireRight (mkTitle "Added")

            withPresented owner (\presented -> addArticle (presentedWriter presented) url title) >>= (@?= Right Accepted)
            readWith owner (SingleArticle generated) >>= assertSame (Right [Revised (newArticle generated title url instant) (Revision 0)])
        , testCase "a deletion reaches only the collection of its bearer and can be repeated" . withCollections $ \directory root -> do
            createCollection (collectionFile directory otherCollection) otherCollection (ownerGrant otherCollection otherDigest) [articleFixture]
            let owner = holderOf root goldenToken
                other = holderOf root otherToken

            deleteWith owner articleIdentifier >>= (@?= Right ())
            deleteWith owner articleIdentifier >>= (@?= Right ())
            readWith owner AllArticles >>= assertSame (Right [])
            readWith other AllArticles >>= assertSame (Right [revised articleFixture])
        , testCase "the presented grant is described and its collection named" . withCollections $ \_ root -> do
            let owner = holderOf root goldenToken
            withPresented owner (describeGrant . presentedGrant) >>= (@?= Right ownerView)
            withPresented owner (pure . presentedCollection) >>= (@?= collection)
        , testCase "a missing collection is denied without creating a file" . withCollections $ \directory root -> do
            let other = holderOf root otherToken
            before <- listDirectory directory

            withPresented other (describeGrant . presentedGrant) >>= (@?= Left ReadDenied)
            readWith other AllArticles >>= assertLeft ReadDenied
            changeWith other articleIdentifier (articleTitle (storedArticle articleFixture)) (Revision 0) >>= assertLeft EditDenied
            deleteWith other articleIdentifier >>= (@?= Left EditDenied)
            listDirectory directory >>= (@?= before)
        , testCase "a symlinked collection file is a fault, not a denial" . withSystemTempDirectory "eselsohr-runtime" $ \directory -> do
            root <- requireRight =<< mkCollectionDirectory directory
            let target = directory </> "target.sqlite"
            createCollection target collection (ownerGrant collection goldenDigest) [articleFixture]
            createSymbolicLink target (collectionFile directory collection)
            let owner = holderOf root goldenToken

            readWith owner AllArticles >>= assertLeft (ReadFault Unavailable)
        , testCase "a read-only bearer can neither change nor delete an article" . withCollections $ \directory root -> do
            addDelegatedReader (collectionFile directory collection)
            let reader = holderOf root zeroToken
                owner = holderOf root goldenToken
            newTitle <- requireRight (mkTitle "Not allowed")

            changeWith reader articleIdentifier newTitle (Revision 0) >>= assertLeft EditDenied
            markWith reader articleIdentifier Read (Revision 0) >>= assertLeft EditDenied
            deleteWith reader articleIdentifier >>= (@?= Left EditDenied)
            readWith owner AllArticles >>= assertSame (Right [revised articleFixture])
        , testCase "a read-state change is listed afterwards and conflicts when repeated" . withCollections $ \_ root -> do
            let owner = holderOf root goldenToken
                expected = revised (StoredArticle (setReadState Read (storedArticle articleFixture)) 1)
            markWith owner articleIdentifier Read (Revision 0) >>= assertSame (Right expected)
            markWith owner articleIdentifier Read (Revision 0) >>= assertLeft EditConflict
            readWith owner AllArticles >>= assertSame (Right [expected])
        , testCase "revoking an ancestor denies the next call" . withCollections $ \directory root -> do
            let path = collectionFile directory collection
            addDelegatedReader path
            let reader = holderOf root zeroToken

            readWith reader AllArticles >>= assertSame (Right [revised articleFixture])
            requireRight =<< withExistingFile path revokeChild
            readWith reader AllArticles >>= assertLeft ReadDenied
        , testCase "expiry between calls through an advancing clock denies the later call" . withCollections $ \directory root -> do
            addDelegatedReader (collectionFile directory collection)
            now <- newIORef instant
            let reader = Holder (CollectionHost root (readIORef now) fixedBytes) zeroToken

            readWith reader AllArticles >>= assertSame (Right [revised articleFixture])
            writeIORef now afterDeadline
            readWith reader AllArticles >>= assertLeft ReadDenied
        , testCase "a malformed stored row is corruption" . withCollections $ \directory root -> do
            requireRight =<< withExistingFile (collectionFile directory collection) (`SQL.execute_` "UPDATE article SET url = 'invalid'")
            let owner = holderOf root goldenToken

            readWith owner AllArticles >>= assertLeft (ReadFault Corrupt)
        , testCase "a held write lock is a retryable fault" . withCollections $ \directory root -> do
            let owner = holderOf root goldenToken
            newTitle <- requireRight (mkTitle "Blocked")

            SQL.withConnection (collectionFile directory collection) $ \holder -> do
                SQL.execute_ holder "BEGIN IMMEDIATE"
                result <- await (changeWith owner articleIdentifier newTitle (Revision 0))
                assertLeft (EditFault Busy) result
                SQL.execute_ holder "ROLLBACK"
            readWith owner AllArticles >>= assertSame (Right [revised articleFixture])
        , testCase "each operation opens the current collection file" . withCollections $ \directory root -> do
            let owner = holderOf root goldenToken
            replacementTitle <- requireRight (mkTitle "Replacement")
            let replacement = directory </> "replacement.tmp"

            readWith owner AllArticles >>= assertSame (Right [revised articleFixture])
            createCollection replacement collection (ownerGrant collection goldenDigest) [retitled replacementTitle 3 articleFixture]
            renameFile replacement (collectionFile directory collection)
            readWith owner AllArticles >>= assertSame (Right [revised (retitled replacementTitle 3 articleFixture)])
        , testCase "the clock and the generator of the host are sampled inside each transaction" . withCollections $ \directory root -> do
            let path = collectionFile directory collection
            newTitle <- requireRight (mkTitle "Sampled")
            url <- requireRight (parseWebUrl "https://example.com/sampled")

            samples <- newIORef []
            SQL.withConnection path $ \probe -> do
                let sample = sampleLock probe samples
                    owner = Holder (CollectionHost root (instant <$ sample) (\count -> sample >> fixedBytes count)) goldenToken
                readWith owner AllArticles >>= assertSame (Right [revised articleFixture])
                changeWith owner articleIdentifier newTitle (Revision 0) >>= assertSame (Right (revised (retitled newTitle 1 articleFixture)))
                withPresented owner (\presented -> addArticle (presentedWriter presented) url newTitle) >>= (@?= Right Accepted)

            observed <- readIORef samples
            length observed @?= 4
            assertBool "a sample occurred outside a transaction" (and observed)
        ]

------------------------------------------------------------------------
-- Presented bearers
------------------------------------------------------------------------

presentedTests :: TestTree
presentedTests =
    testGroup
        "Presented bearers"
        [ testCase "a created owner bearer reads its collection" . withSystemTempDirectory "eselsohr-bind" $ \path -> do
            directory <- requireRight =<< mkCollectionDirectory path
            owner <- requireRight =<< Create.createCollection getRandomBytes directory
            readWith (holderOf directory (renderBearer owner)) AllArticles >>= assertSame (Right [])
        , testCase "malformed and oversized text yields no capabilities" . withSystemTempDirectory "eselsohr-bind" $ \path -> do
            directory <- requireRight =<< mkCollectionDirectory path
            forM_ ["", "v2.", Text.dropEnd 1 goldenToken, goldenToken <> "A", Text.replicate 1000000 "A"] $ \text -> do
                rejected <- runEff $ \io ->
                    withHost io (CollectionHost directory (pure instant) fixedBytes) $ \collections -> pure (isNothing (present collections text))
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
        [ testCase "a read and title change at the returned revision runs with the presented capabilities" . withCollections $ \_ root -> do
            let owner = holderOf root goldenToken
            newTitle <- requireRight (mkTitle "Retitled")
            let expected = revised (retitled newTitle 1 articleFixture)

            retitleWith owner articleIdentifier newTitle >>= assertSame (Right expected)
            readWith owner AllArticles >>= assertSame (Right [expected])
        , testCase "a missing article stops before the title change" . withCollections $ \_ root -> do
            let owner = holderOf root goldenToken
            missing <- requireRight (parseArticleId "123e4567-e89b-42d3-a456-426614174099")

            retitleWith owner missing (articleTitle (storedArticle articleFixture)) >>= assertLeft NoSingleArticle
        , testCase "a read-only route runs with only the reader under an owner bearer" . withCollections $ \_ root -> do
            let owner = holderOf root goldenToken
            withPresented owner (readOnlyRoute . presentedReader) >>= assertSame (Right [articleTitle (storedArticle articleFixture)])
        ]

-- | A route that receives only the reader, which admits no write, whatever the bearer permits.
readOnlyRoute :: (e <: es) => ArticleReader e -> Eff es (Either ReadFailure [Title])
readOnlyRoute reader = fmap (map (articleTitle . revisedValue)) <$> listArticles reader AllArticles

data RetitleFailure = ReadFailed ReadFailure | NoSingleArticle | EditFailed EditFailure
    deriving stock (Eq, Show)

-- | Read one article and change its title at the revision just read.
retitleArticle :: (e1 <: es, e2 <: es) => ArticleReader e1 -> ArticleWriter e2 -> ArticleId -> Title -> Eff es (Either RetitleFailure (Revised Article))
retitleArticle reader writer identifier title = do
    selected <- listArticles reader (SingleArticle identifier)
    case selected of
        Left failure -> pure (Left (ReadFailed failure))
        Right [Revised _ current] -> first EditFailed <$> changeTitle writer identifier title current
        Right _ -> pure (Left NoSingleArticle)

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
        [ testCase "an exception from the clock propagates after rollback" . withCollections $ \directory root -> do
            newTitle <- requireRight (mkTitle "Never stored")
            let failing = Holder (CollectionHost root (throwIO CallbackFailure) fixedBytes) goldenToken

            result <- try @CallbackFailure (changeWith failing articleIdentifier newTitle (Revision 0))
            case result of
                Left exception -> exception @?= CallbackFailure
                Right _ -> assertFailure "exception was swallowed"
            assertUnchangedAndReleased directory root
        , testCase "cancellation inside a write transaction propagates after rollback" . withCollections $ \directory root -> do
            newTitle <- requireRight (mkTitle "Never stored")
            entered <- newEmptyMVar
            blocked <- newEmptyMVar @()
            finished <- newEmptyMVar
            let blocking = Holder (CollectionHost root (putMVar entered () >> takeMVar blocked >> pure instant) fixedBytes) goldenToken
                action = changeWith blocking articleIdentifier newTitle (Revision 0)

            bracket (forkFinally action (putMVar finished)) killThread $ \thread -> do
                await (takeMVar entered)
                killThread thread

                outcome <- await (takeMVar finished)
                case outcome of
                    Left exception -> fromException exception @?= Just ThreadKilled
                    Right _ -> assertFailure "cancellation was swallowed"
            assertUnchangedAndReleased directory root
        ]

-- | The article keeps its title and revision, and another connection can take the write lock.
assertUnchangedAndReleased :: FilePath -> CollectionDirectory -> Assertion
assertUnchangedAndReleased directory root = do
    let owner = holderOf root goldenToken
    readWith owner AllArticles >>= assertSame (Right [revised articleFixture])
    released <- withExistingFile (collectionFile directory collection) $ \other ->
        bracket_ (SQL.execute_ other "BEGIN EXCLUSIVE") (SQL.execute_ other "ROLLBACK") (pure ())
    requireRight released

------------------------------------------------------------------------
-- Presentation fixtures
------------------------------------------------------------------------

readWith :: Holder -> ArticleSelection -> IO (Either ReadFailure [Revised Article])
readWith holder selection = withPresented holder $ \presented -> listArticles (presentedReader presented) selection

changeWith :: Holder -> ArticleId -> Title -> Revision -> IO (Either EditFailure (Revised Article))
changeWith holder identifier title expected = withPresented holder $ \presented ->
    changeTitle (presentedWriter presented) identifier title expected

markWith :: Holder -> ArticleId -> ArticleState -> Revision -> IO (Either EditFailure (Revised Article))
markWith holder identifier state expected = withPresented holder $ \presented ->
    changeReadState (presentedWriter presented) identifier state expected

deleteWith :: Holder -> ArticleId -> IO (Either EditFailure ())
deleteWith holder identifier = withPresented holder $ \presented -> deleteArticle (presentedWriter presented) identifier

holderOf :: CollectionDirectory -> Text.Text -> Holder
holderOf root = Holder (CollectionHost root (pure instant) fixedBytes)

-- | A generator that returns the bytes from 0xf0 to 0xff each time, which are enough for one identifier.
fixedBytes :: Int -> IO ByteString.ByteString
fixedBytes count = pure . ByteString.pack $ take count [0xf0 ..]

-- | A collections directory containing collection A with its owner grant and one article.
withCollections :: (FilePath -> CollectionDirectory -> IO a) -> IO a
withCollections use = withSystemTempDirectory "eselsohr-runtime" $ \directory -> do
    root <- requireRight =<< mkCollectionDirectory directory
    createCollection (collectionFile directory collection) collection (ownerGrant collection goldenDigest) [articleFixture]
    use directory root

createCollection :: FilePath -> CollectionId -> StoredGrant -> [StoredArticle] -> IO ()
createCollection path owner grant articles = do
    writeFile path ""
    created <- withExistingFile path $ \connection -> do
        requireRight =<< initializeSchema connection owner
        insertGrant connection owner grant
        mapM_ (insertArticle connection) articles
    requireRight created

collectionFile :: FilePath -> CollectionId -> FilePath
collectionFile directory owner = directory </> Text.unpack (renderCollectionId owner) <> ".sqlite"

ownerGrant :: CollectionId -> ByteString.ByteString -> StoredGrant
ownerGrant owner digest = rootFixture{storedGrant = (storedGrant rootFixture){grantScope = WholeCollection owner}, storedTokenHash = digest}

-- | Delegate read-only access from the owner through a child to the grandchild bearer for 'zeroToken'.
addDelegatedReader :: FilePath -> IO ()
addDelegatedReader path = do
    grandchild <- requireRight (parseCapabilityId "123e4567-e89b-42d3-a456-426614174005")
    let delegated identifier parent permissions depth digest = StoredGrant (GrantSnapshot identifier (Just parent) (WholeCollection collection) (Set.fromList permissions) (Just deadline) depth) digest Nothing
    inserted <- withExistingFile path $ \connection -> do
        insertGrant connection collection (delegated childIdentifier rootIdentifier [ReadArticles, Delegate] 1 (ByteString.replicate 32 2))
        insertGrant connection collection (delegated grandchild childIdentifier [ReadArticles] 2 zeroDigest)
    requireRight inserted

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

ownerView :: GrantView
ownerView = GrantView (Set.fromList [minBound .. maxBound]) (WholeCollection collection) Nothing

instant, deadline, afterDeadline :: UTCTime
instant = fromTimestamp 1000000
deadline = fromTimestamp 2000000
afterDeadline = fromTimestamp 2000001
