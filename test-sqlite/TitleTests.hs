{- |
Module      : TitleTests
Description : Tests of the protected edits of titles, tags, and read states
-}
module TitleTests (titleTests, stateTests) where

import Control.Monad (filterM, foldM_, forM_, (>=>))
import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection (..), Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article
import Eselsohr.Capability
import Eselsohr.Id
import Eselsohr.Store (EditResult (..))
import Eselsohr.Store.SQLite.Articles
import Eselsohr.Store.SQLite.Bearer (Bearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Holder (Holder (..))
import LinkTree (interleaved)
import OwnedCollection
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

titleTests :: TestTree
titleTests = testGroup "Protected edit of title and tags" [authorityTests, revisionTests, tagTests]

------------------------------------------------------------------------
-- Authority and sealed payload
------------------------------------------------------------------------

authorityTests :: TestTree
authorityTests =
    testGroup
        "Authority and sealed payload"
        [ testCase "named owner change commits exact title and preserves other fields and articles" . withTitleDatabase $ \path connection bearer -> do
            title <- requireRight (mkTitle "quotes ' \" ; -- ? & # é 😀")
            let expected = renamed title 1 articleFixture

            writeAt connection bearer articleIdentifier title 0 >>= assertEdited connection expected
            assertStored connection secondArticle
            requireRight =<< withFileAt path (`assertStored` expected)
            assertAutocommit connection
        , testCase "a change stores the folded title, and matching text changes nothing" . withTitleDatabase $ \_ connection bearer -> do
            title <- requireRight (mkTitle "Über Straßen")
            let folded = SQL.query_ connection "SELECT title_folded FROM article ORDER BY revision" :: IO [Only Text]
            writeAt connection bearer articleIdentifier title 0 >>= assertEdited connection (renamed title 1 articleFixture)
            folded >>= (@?= map Only ["über strassen", "a title"])
            writeAt connection bearer articleIdentifier title 1 >>= assertEdited connection (renamed title 1 articleFixture)
            folded >>= (@?= map Only ["über strassen", "a title"])
        , testCase "all Read and ChangeTitles combinations enforce both permissions including no-ops" $
            forM_ [[], [ReadArticles], [ChangeTitles], [ReadArticles, ChangeTitles], [AddArticles]] $ \permissions ->
                withTitleDatabase $ \_ connection _ -> do
                    let grant = titleChild{storedGrant = (storedGrant titleChild){grantPermissions = Set.fromList permissions}}
                    insertGrant connection grant
                    bearer <- bearerFor zeroToken

                    forM_ [articleTitle (storedArticle articleFixture), newTitle] $ \title -> do
                        result <- writeAt connection bearer articleIdentifier title 0
                        if ReadArticles `elem` permissions && ChangeTitles `elem` permissions
                            then assertEdited connection (renamed title (if title == newTitle then 1 else 0) articleFixture) result
                            else assertLeft StoreDenied result
                    assertAutocommit connection
        , testCase "article-scoped authority cannot change a different article" . withTitleDatabase $ \_ connection _ -> do
            bearer <- installChild connection
            writeAt connection bearer secondIdentifier newTitle 7 >>= assertLeft StoreDenied
            assertStored connection secondArticle
        , testCase "unknown and add-only bearers deny before article reads and revision checks" . withTitleDatabase $ \_ connection _ -> do
            bearer <- bearerFor zeroToken
            SQL.execute_ connection "PRAGMA foreign_keys = OFF"
            SQL.execute_ connection "DROP TABLE article"
            SQL.execute_ connection "PRAGMA foreign_keys = ON"
            forM_ [-1, 0, 1, limit + 1] (writeAt connection bearer articleIdentifier newTitle >=> assertLeft StoreDenied)

            let grant = titleChild{storedGrant = (storedGrant titleChild){grantScope = WholeCollection, grantPermissions = Set.singleton AddArticles}}
            SQL.execute_ connection "PRAGMA foreign_keys = OFF"
            insertGrant connection grant
            SQL.execute_ connection "PRAGMA foreign_keys = ON"
            forM_ [-1, 0, 1, limit + 1] (writeAt connection bearer articleIdentifier newTitle >=> assertLeft StoreDenied)
            assertAutocommit connection
        , testCase "a checked request keeps its article, changes, and revision after another check" . withTitleDatabase $ \_ connection bearer -> do
            result <- runWriteTransaction (Holder connection bearer (pure instant)) $ do
                first <- checkEdit articleIdentifier (titled newTitle) 0
                second <- checkEdit secondIdentifier (onlyTags (tagsFrom "second")) 7
                stale <- checkEdit secondIdentifier (titled otherTitle) 6
                (,,) <$> writeEdit first <*> writeEdit second <*> writeEdit stale

            result @?= Right (Edited, Edited, EditConflict)
            mapM_ (assertStored connection) [renamed newTitle 1 articleFixture, tagged (tagsFrom "second") 8 secondArticle]
        ]

------------------------------------------------------------------------
-- Revision and stored state
------------------------------------------------------------------------

revisionTests :: TestTree
revisionTests =
    testGroup
        "Revision and stored state"
        [ testCase "older and newer expected revisions conflict for changes and no-ops" . withTitleDatabase $ \_ connection bearer -> do
            forM_ [6, 8] $ \revision -> forM_ [newTitle, articleTitle (storedArticle secondArticle)] $ \title -> do
                writeAt connection bearer secondIdentifier title revision >>= (@?= Right EditConflict)
                assertStored connection secondArticle
        , testCase "negative and oversized submitted revisions fail without narrowing" . withTitleDatabase $ \_ connection bearer -> do
            forM_ [-1, limit + 1, 2 ^ (100 :: Int)] (writeAt connection bearer articleIdentifier newTitle >=> (@?= Right EditConflict))
            assertStored connection articleFixture
        , testCase "matching no-ops perform no UPDATE even at maximum revision" . withTitleDatabase $ \_ connection bearer -> do
            forM_ [0, limit] $ \revision -> do
                SQL.execute connection "UPDATE article SET revision = ? WHERE id = ?" (revision, articleBytes)
                before <- totalChanges connection
                let expected = articleFixture{storedRevision = revision}

                writeAt connection bearer articleIdentifier (articleTitle (storedArticle articleFixture)) revision >>= assertEdited connection expected
                totalChanges connection >>= (@?= before)
                assertStored connection expected
        , testCase "committed changes increment once and counter exhaustion leaves the last title intact" . withTitleDatabase $ \_ connection bearer -> do
            SQL.execute connection "UPDATE article SET revision = ? WHERE id = ?" (limit - 1, articleBytes)
            let expected = renamed newTitle limit articleFixture

            writeAt connection bearer articleIdentifier newTitle (limit - 1) >>= assertEdited connection expected
            writeAt connection bearer articleIdentifier otherTitle limit >>= assertLeft StoreCorrupt
            assertStored connection expected
        , testCase "an authorized edit of a missing article is a conflict" . withTitleDatabase $ \_ connection bearer -> do
            writeAt connection bearer missingIdentifier newTitle 0 >>= (@?= Right EditConflict)
            assertStored connection articleFixture
        , testCase "malformed selected values and SQL types fail before writing" $
            forM_ ["title = ''", "title = CAST(x'ff' AS TEXT)", "revision = -1", "revision = 'bad'", "revision = 9223372036854775808", "created_at = NULL"] $ \assignment ->
                withTitleDatabase $ \_ connection bearer -> do
                    loosenArticles connection
                    SQL.execute connection ("UPDATE article SET " <> assignment <> " WHERE id = ?") (Only articleBytes)
                    before <- totalChanges connection

                    writeAt connection bearer articleIdentifier newTitle 0 >>= assertLeft StoreCorrupt
                    totalChanges connection >>= (@?= before)
                    assertAutocommit connection
        , testCase "duplicate target rows are corruption without an UPDATE" . withTitleDatabase $ \_ connection bearer -> do
            loosenArticles connection
            insertArticle connection articleFixture{storedArticle = retag noTags (storedArticle articleFixture)}
            before <- totalChanges connection

            writeAt connection bearer articleIdentifier newTitle 0 >>= assertLeft StoreCorrupt
            totalChanges connection >>= (@?= before)
        , testCase "unselected malformed article is not loaded or changed" . forM_ [("''", ""), ("CAST(x'ff' AS TEXT)", "FF")] $ \(title, stored) -> withTitleDatabase $ \_ connection bearer -> do
            SQL.execute_ connection "PRAGMA ignore_check_constraints = ON"
            SQL.execute connection ("UPDATE article SET title = " <> title <> " WHERE id = ?") . Only =<< requireRight (toArticleBytes secondIdentifier)
            writeAt connection bearer articleIdentifier newTitle 0 >>= assertEdited connection (renamed newTitle 1 articleFixture)
            identifier <- requireRight (toArticleBytes secondIdentifier)
            SQL.query connection "SELECT hex(title), revision FROM article WHERE id = ?" (Only identifier) >>= (@?= [(stored :: Text, 7 :: Int64)])
        , testCase "a change of another number of rows than one is corruption" . withTitleDatabase $ \_ connection bearer -> do
            SQL.execute_ connection "CREATE TRIGGER ignoring BEFORE UPDATE ON article BEGIN SELECT RAISE(IGNORE); END"
            writeAt connection bearer articleIdentifier newTitle 0 >>= assertLeft StoreCorrupt
            assertStored connection articleFixture
        , testCase "an edit that waits for another one conflicts with it" . withTitleDatabase $ \path connection bearer -> do
            let retitle opened title clock = writeWithClock clock opened bearer articleIdentifier title 0
            result <- withFileAt path $ \other -> interleaved (retitle connection newTitle) (retitle other otherTitle (pure instant))
            result @?= Right (Right Edited, Right EditConflict)
            assertStored connection (renamed newTitle 1 articleFixture)
        ]

------------------------------------------------------------------------
-- Tags
------------------------------------------------------------------------

tagTests :: TestTree
tagTests =
    testGroup
        "Tags"
        [ testCase "an edit replaces the title and the tags of one article at one revision" . withTitleDatabase $ \path connection bearer -> do
            let edit title tags = editArticle (Holder connection bearer (pure instant)) articleIdentifier (NewTitle title :| [NewTags (tagsFrom tags)])
                first = renamed newTitle 1 (tagged (tagsFrom "haskell, security") 1 articleFixture)
                second = tagged (tagsFrom "Über") 2 first
                third = tagged noTags 3 second
            edit newTitle "security, haskell" 0 >>= assertEdited connection first
            edit newTitle "über" 1 >>= assertEdited connection second
            edit newTitle "" 2 >>= assertEdited connection third
            requireRight =<< withFileAt path (`assertStored` third)
            assertStored connection secondArticle
            SQL.query connection "SELECT count(*) FROM article_tag WHERE article_id = ?" (Only articleBytes) >>= (@?= [Only (0 :: Int)])
        , testCase "an edit needs Read and the permission for each value that it names, also if it changes nothing" $
            forM_ ((<>) <$> filterM (const [False, True]) [ReadArticles, ChangeTitles, ChangeTags] <*> [[], [AddArticles, ChangeReadState, DeleteArticles]]) $ \permissions ->
                withTitleDatabase $ \_ connection _ -> do
                    bearer <- installState connection permissions
                    let title = articleTitle (storedArticle articleFixture)
                        edits =
                            [ (titled title, [ChangeTitles])
                            , (onlyTags storedTags, [ChangeTags])
                            , (NewTitle title :| [NewTags storedTags], [ChangeTitles, ChangeTags])
                            , (titled newTitle, [ChangeTitles])
                            , (onlyTags (tagsFrom "new"), [ChangeTags])
                            , (NewTitle otherTitle :| [NewTags noTags], [ChangeTitles, ChangeTags])
                            , (NewTags (tagsFrom "last") :| [NewTitle title], [ChangeTitles, ChangeTags])
                            ]
                        attempt current (changes, needed) = do
                            result <- editArticle (Holder connection bearer (pure instant)) articleIdentifier changes (storedRevision current)
                            if all (`elem` permissions) (ReadArticles : needed)
                                then let expected = edited changes current in assertEdited connection expected result >> pure expected
                                else assertLeft StoreDenied result >> assertStored connection current >> pure current
                    foldM_ attempt articleFixture edits

                    forM_ edits $ \(changes, _) ->
                        editArticle (Holder connection bearer (pure instant)) secondIdentifier changes 7 >>= assertLeft StoreDenied
                    assertStored connection secondArticle
        , testCase "a conflict changes no tags, also for those that are stored" . withTitleDatabase $ \_ connection bearer -> do
            forM_ ((,) <$> [6, 8] <*> [articleTags (storedArticle secondArticle), tagsFrom "new", noTags]) $ \(revision, tags) ->
                tagAt connection bearer secondIdentifier tags revision >>= (@?= Right EditConflict)
            assertStored connection secondArticle
        , testCase "the last revision admits only stored tags, for which nothing is written" . withTitleDatabase $ \_ connection bearer -> do
            SQL.execute connection "UPDATE article SET revision = ? WHERE id = ?" (limit, articleBytes)
            before <- totalChanges connection
            tagAt connection bearer articleIdentifier storedTags limit >>= assertEdited connection articleFixture{storedRevision = limit}
            forM_ [tagsFrom "new", noTags] $ \tags -> tagAt connection bearer articleIdentifier tags limit >>= assertLeft StoreCorrupt
            totalChanges connection >>= (@?= before)
            assertStored connection articleFixture{storedRevision = limit}
        , testCase "another title or read state writes no tags" . withTitleDatabase $ \_ connection bearer -> do
            SQL.execute_ connection "CREATE TRIGGER keep_tags BEFORE DELETE ON article_tag BEGIN SELECT RAISE(ABORT, 'fixture'); END"
            writeAt connection bearer articleIdentifier newTitle 0 >>= assertEdited connection (renamed newTitle 1 articleFixture)
            markAt connection bearer articleIdentifier Read 1 >>= assertEdited connection (marked Read 2 (renamed newTitle 1 articleFixture))
            tagAt connection bearer articleIdentifier noTags 2 >>= assertLeft StoreFault
        ]

------------------------------------------------------------------------
-- Read-state changes
------------------------------------------------------------------------

stateTests :: TestTree
stateTests =
    testGroup
        "Protected read-state change"
        [ testCase "the owner marks an article read and unread, and nothing else changes" . withTitleDatabase $ \path connection bearer -> do
            forM_ [(Read, 1), (Unread, 2)] $ \(state, revision) -> do
                let expected = marked state revision articleFixture
                markAt connection bearer articleIdentifier state (revision - 1) >>= assertEdited connection expected
                requireRight =<< withFileAt path (`assertStored` expected)
                assertStored connection secondArticle
            assertAutocommit connection
        , testCase "only Read and ChangeReadState together permit a change or a no-op" $
            forM_ (filterM (const [False, True]) [ReadArticles, ChangeReadState, ChangeTitles, AddArticles]) $ \permissions ->
                withTitleDatabase $ \_ connection _ -> do
                    bearer <- installState connection permissions
                    forM_ [(Unread, 0), (Read, 1)] $ \(state, resulting) -> do
                        result <- markAt connection bearer articleIdentifier state 0
                        if ReadArticles `elem` permissions && ChangeReadState `elem` permissions
                            then assertEdited connection (marked state resulting articleFixture) result
                            else assertLeft StoreDenied result >> assertStored connection articleFixture
        , testCase "article-scoped authority cannot change a different article" . withTitleDatabase $ \_ connection _ -> do
            bearer <- installState connection [ReadArticles, ChangeReadState]
            markAt connection bearer secondIdentifier Read 7 >>= assertLeft StoreDenied
            assertStored connection secondArticle
        , testCase "a denial precedes article reads and revision checks" . withTitleDatabase $ \_ connection _ -> do
            bearer <- installState connection [ReadArticles, ChangeTitles]
            SQL.execute_ connection "PRAGMA foreign_keys = OFF"
            SQL.execute_ connection "DROP TABLE article"
            SQL.execute_ connection "PRAGMA foreign_keys = ON"
            forM_ [-1, 0, 1, limit + 1] (markAt connection bearer articleIdentifier Read >=> assertLeft StoreDenied)
        , testCase "older and newer revisions conflict for changes and no-ops" . withTitleDatabase $ \_ connection bearer -> do
            forM_ ((,) <$> [6, 8] <*> [Read, Unread]) $ \(revision, state) ->
                markAt connection bearer secondIdentifier state revision >>= (@?= Right EditConflict)
            assertStored connection secondArticle
        , testCase "an article at the same revision stays unchanged" . withTitleDatabase $ \_ connection bearer -> do
            SQL.execute_ connection "UPDATE article SET revision = 7"
            markAt connection bearer articleIdentifier Read 7 >>= assertEdited connection (marked Read 8 articleFixture)
            assertStored connection secondArticle
        , testCase "title and read-state changes share the revision and keep each other's field" . withTitleDatabase $ \_ connection bearer -> do
            let both = marked Read 2 (renamed newTitle 1 articleFixture)
            writeAt connection bearer articleIdentifier newTitle 0 >>= assertEdited connection (renamed newTitle 1 articleFixture)
            markAt connection bearer articleIdentifier Read 0 >>= (@?= Right EditConflict)
            markAt connection bearer articleIdentifier Read 1 >>= assertEdited connection both
            writeAt connection bearer articleIdentifier otherTitle 2 >>= assertEdited connection (renamed otherTitle 3 both)
        , testCase "a missing article and a revision outside the stored range are reported" . withTitleDatabase $ \_ connection bearer -> do
            markAt connection bearer missingIdentifier Read 0 >>= (@?= Right EditConflict)
            forM_ [-1, limit + 1] (markAt connection bearer articleIdentifier Read >=> (@?= Right EditConflict))
            assertStored connection articleFixture
        , testCase "the last revision admits only no-ops, which perform no UPDATE" . withTitleDatabase $ \_ connection bearer -> do
            SQL.execute connection "UPDATE article SET revision = ? WHERE id = ?" (limit - 1, articleBytes)
            let expected = marked Read limit articleFixture
            markAt connection bearer articleIdentifier Read (limit - 1) >>= assertEdited connection expected

            before <- totalChanges connection
            markAt connection bearer articleIdentifier Read limit >>= assertEdited connection expected
            markAt connection bearer articleIdentifier Unread limit >>= assertLeft StoreCorrupt
            totalChanges connection >>= (@?= before)
            assertStored connection expected
        ]

------------------------------------------------------------------------
-- Fixtures and database checks
------------------------------------------------------------------------

limit :: Integer
limit = toInteger (maxBound :: Int64)

newTitle, otherTitle :: Title
newTitle = valid (mkTitle "Changed title")
otherTitle = valid (mkTitle "Other title")

secondIdentifier, missingIdentifier :: ArticleId
secondIdentifier = articleId (storedArticle secondArticle)
missingIdentifier = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174099")

articleBytes :: ByteString
articleBytes = valid (toArticleBytes articleIdentifier)

titleChild :: StoredGrant
titleChild = childFixture{storedGrant = (storedGrant childFixture){grantExpiresAt = Just deadline, grantPermissions = Set.fromList [ReadArticles, ChangeTitles]}, storedTokenHash = zeroDigest}

tagsFrom :: Text -> Tags
tagsFrom = valid . parseTags

tagged :: Tags -> Integer -> StoredArticle -> StoredArticle
tagged tags revision current = StoredArticle (retag tags (storedArticle current)) revision

renamed :: Title -> Integer -> StoredArticle -> StoredArticle
renamed title revision current = StoredArticle (rename title (storedArticle current)) revision

-- | The article after the changes, at the next revision if one of them differs from it.
edited :: NonEmpty Change -> StoredArticle -> StoredArticle
edited changes current
    | article == storedArticle current = current
    | otherwise = StoredArticle article (storedRevision current + 1)
  where
    article = foldl' (flip applyChange) (storedArticle current) changes

marked :: ArticleState -> Integer -> StoredArticle -> StoredArticle
marked state revision current = StoredArticle (setReadState state (storedArticle current)) revision

withTitleDatabase :: (FilePath -> Connection -> Bearer -> IO a) -> IO a
withTitleDatabase = withOwner [articleFixture, secondArticle]

installChild :: Connection -> IO Bearer
installChild connection = do
    insertGrant connection titleChild
    bearerFor zeroToken

installState :: Connection -> [Permission] -> IO Bearer
installState connection permissions = do
    insertGrant connection titleChild{storedGrant = (storedGrant titleChild){grantPermissions = Set.fromList permissions}}
    bearerFor zeroToken

writeAt :: Connection -> Bearer -> ArticleId -> Title -> Integer -> IO (Either StoreError EditResult)
writeAt = writeWithClock (pure instant)

writeWithClock :: IO UTCTime -> Connection -> Bearer -> ArticleId -> Title -> Integer -> IO (Either StoreError EditResult)
writeWithClock clock connection bearer identifier = editArticle (Holder connection bearer clock) identifier . titled

storedTags :: Tags
storedTags = articleTags (storedArticle articleFixture)

tagAt :: Connection -> Bearer -> ArticleId -> Tags -> Integer -> IO (Either StoreError EditResult)
tagAt connection bearer identifier = editArticle (Holder connection bearer (pure instant)) identifier . onlyTags

titled :: Title -> NonEmpty Change
titled = NonEmpty.singleton . NewTitle

onlyTags :: Tags -> NonEmpty Change
onlyTags = NonEmpty.singleton . NewTags

markAt :: Connection -> Bearer -> ArticleId -> ArticleState -> Integer -> IO (Either StoreError EditResult)
markAt connection bearer identifier = editArticle (Holder connection bearer (pure instant)) identifier . marking

marking :: ArticleState -> NonEmpty Change
marking = NonEmpty.singleton . NewReadState

assertEdited :: Connection -> StoredArticle -> Either StoreError EditResult -> IO ()
assertEdited connection expected result = do
    result @?= Right Edited
    assertStored connection expected

assertStored :: Connection -> StoredArticle -> IO ()
assertStored connection expected = do
    identifier <- requireRight . toArticleBytes . articleId $ storedArticle expected
    rows <- SQL.query connection (selectArticles <> " WHERE id = ?") (Only identifier)
    articles <- requireRight (traverse fromArticleRow rows)
    assertSame [expected] articles

totalChanges :: Connection -> IO [Only Int64]
totalChanges connection = SQL.query_ connection "SELECT total_changes()"
