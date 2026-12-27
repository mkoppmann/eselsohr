{- |
Module      : EditTests
Description : Tests of editing the title, the tags, and the read state of an article

The tests edit 'articleFixture' at revision 0 beside 'otherArticle'.
-}
module EditTests (editTests) where

import Control.Monad (filterM, foldM_, forM_, (>=>))
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Database.SQLite.Simple (Connection, Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article
import Eselsohr.Capability
import Eselsohr.Store (EditResult (..))
import Eselsohr.Store.SQLite.Articles
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Holder (Holder (..))
import LinkTree
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))

editTests :: TestTree
editTests = testGroup "Edits" [storedTests, permissionTests, revisionTests, corruptionTests]

------------------------------------------------------------------------
-- Stored values
------------------------------------------------------------------------

storedTests :: TestTree
storedTests =
    testGroup
        "Stored values"
        [ testCase "each edit stores its values at the next revision and changes nothing else" . withBoth $ \connection owner -> do
            foldM_
                ( \current changes -> do
                    let expected = StoredArticle (foldl' (flip applyChange) (storedArticle current) changes) (storedRevision current + 1)
                    editArticle owner articleIdentifier changes (storedRevision current) >>= (@?= Right Edited)
                    withAnother connection (storedArticles >=> assertSame [expected, otherArticle])
                    pure expected
                )
                articleFixture
                [ NewTitle (titled "quotes ' \" ; -- ? & # é 😀") :| []
                , NewReadState Read :| []
                , NewTags (tagsFrom "security, api") :| [NewTitle newTitle]
                , NewTags (tagsFrom "über") :| []
                , NewReadState Unread :| [NewTags noTags]
                ]
        , testCase "the folded title is stored beside the title" . withBoth $ \connection owner -> do
            let folded = SQL.query_ connection "SELECT title_folded FROM article ORDER BY revision" :: IO [Only Text]
            forM_ [0, 1] $ \revision -> do
                editArticle owner articleIdentifier (NewTitle (titled "Über Straßen") :| []) revision >>= (@?= Right Edited)
                folded >>= (@?= map Only ["über strassen", "other article"])
        , testCase "an edit to the stored values writes nothing" . withBoth $ \connection owner -> do
            before <- totalChanges connection
            editArticle owner articleIdentifier (NonEmpty.fromList (map (stored . snd) everyChange)) 0 >>= (@?= Right Edited)
            totalChanges connection >>= (@?= before)
        , testCase "another title or read state writes no tags" . withBoth $ \connection owner -> do
            SQL.execute_ connection "CREATE TRIGGER keep_tags BEFORE DELETE ON article_tag BEGIN SELECT RAISE(ABORT, 'fixture'); END"
            editArticle owner articleIdentifier (NewTitle newTitle :| [NewReadState Read]) 0 >>= (@?= Right Edited)
            editArticle owner articleIdentifier (NewTags noTags :| []) 1 >>= (@?= Left StoreFault)
        ]

------------------------------------------------------------------------
-- Permissions
------------------------------------------------------------------------

permissionTests :: TestTree
permissionTests =
    testGroup
        "Permissions"
        [ testCase "an edit needs ReadArticles and the permission of each value, also if it changes nothing" . withBoth $ \connection _ ->
            forM_ ((<>) <$> filterM (const [False, True]) (ReadArticles : map fst everyChange) <*> [[], [AddArticles, DeleteArticles]]) $ \permissions -> do
                holder <- linkWith connection permissions WholeCollection
                forM_ [stored, new] $ \choose -> forM_ [[ChangeTitles], [ChangeTags], [ChangeReadState], [ChangeTitles, ChangeTags], [ChangeReadState, ChangeTitles]] $ \needed -> do
                    [revision] <- map storedRevision . filter ((== articleIdentifier) . articleId . storedArticle) <$> storedArticles connection
                    result <- editArticle holder articleIdentifier (NonEmpty.fromList [choose values | (permission, values) <- everyChange, permission `elem` needed]) revision
                    (permissions, needed, result) @?= (permissions, needed, if all (`elem` permissions) (ReadArticles : needed) then Right Edited else Left StoreDenied)
                SQL.withTransaction connection $ do
                    SQL.execute_ connection "DELETE FROM article WHERE revision <> 7"
                    insertArticle connection articleFixture
        , testCase "a link to one article edits only this one" . withBoth $ \connection _ -> do
            holder <- linkWith connection [minBound .. maxBound] (OneArticle articleIdentifier)
            forM_ everyChange $ \(_, values) -> editArticle holder otherIdentifier (new values :| []) 7 >>= (@?= Left StoreDenied)
            assertArticle connection otherArticle
            editArticle holder articleIdentifier (NonEmpty.fromList (map (new . snd) everyChange)) 0 >>= (@?= Right Edited)
        , testCase "a denial comes before any access to articles and before the check of the revision" . withBoth $ \connection _ -> do
            holder <- linkWith connection [AddArticles, ReadArticles, ChangeTitles] WholeCollection
            withoutForeignKeys connection (SQL.execute_ connection "DROP TABLE article")
            forM_ [-1, 0, 1, lastRevision + 1] $ editArticle holder articleIdentifier (NewReadState Read :| []) >=> (@?= Left StoreDenied)
            editArticle holder articleIdentifier (NewTitle newTitle :| []) 0 >>= (@?= Left StoreFault)
        , testCase "a checked request keeps its article, changes, and revision after another check" . withBoth $ \connection owner -> do
            result <- runWriteTransaction owner $ do
                first <- checkEdit articleIdentifier (NewTitle newTitle :| []) 0
                second <- checkEdit otherIdentifier (NewTags noTags :| []) 7
                stale <- checkEdit otherIdentifier (NewTitle newTitle :| []) 6
                (,,) <$> writeEdit first <*> writeEdit second <*> writeEdit stale
            result @?= Right (Edited, Edited, EditConflict)
            storedArticles connection >>= assertSame [StoredArticle (rename newTitle (storedArticle articleFixture)) 1, StoredArticle (retag noTags (storedArticle otherArticle)) 8]
        ]

------------------------------------------------------------------------
-- Revisions
------------------------------------------------------------------------

revisionTests :: TestTree
revisionTests =
    testGroup
        "Revisions"
        [ testCase "another revision than the stored one conflicts, also if the edit would change nothing" . withBoth $ \connection owner -> do
            forM_ [-1, 1, lastRevision + 1, 2 ^ (64 :: Int)] $ \revision -> forM_ everyChange $ \(permission, values) -> forM_ [stored, new] $ \choose -> do
                result <- editArticle owner articleIdentifier (choose values :| []) revision
                (permission, revision, result) @?= (permission, revision, Right EditConflict)
            storedArticles connection >>= assertSame bothArticles
        , testCase "an edit of a missing article is a conflict" . withBoth $ \_ owner ->
            editArticle owner newIdentifier (NewTitle newTitle :| []) 0 >>= (@?= Right EditConflict)
        , testCase "an edit that waits for another one conflicts with it" . withBoth $ \connection owner -> do
            let edit title holder = editArticle holder articleIdentifier (NewTitle title :| []) 0
            result <- withAnother connection $ \other -> interleaved (edit newTitle . pausedBy owner) (edit (titled "Waiting") owner{holderConnection = other})
            result @?= (Right Edited, Right EditConflict)
            assertArticle connection (StoredArticle (rename newTitle (storedArticle articleFixture)) 1)
        , testCase "only an edit to the stored values is possible at the last revision" . withBoth $ \connection owner -> do
            SQL.execute connection "UPDATE article SET revision = ? WHERE id = ?" (lastRevision - 1, valid (toArticleBytes articleIdentifier))
            editArticle owner articleIdentifier (NewTitle newTitle :| []) (lastRevision - 1) >>= (@?= Right Edited)
            editArticle owner articleIdentifier (NewTitle (articleTitle (storedArticle articleFixture)) :| []) lastRevision >>= (@?= Left StoreCorrupt)
            before <- totalChanges connection
            editArticle owner articleIdentifier (NewTitle newTitle :| [stored values | (permission, values) <- everyChange, permission /= ChangeTitles]) lastRevision >>= (@?= Right Edited)
            totalChanges connection >>= (@?= before)
            assertArticle connection (StoredArticle (rename newTitle (storedArticle articleFixture)) lastRevision)
        ]

------------------------------------------------------------------------
-- Malformed articles
------------------------------------------------------------------------

corruptionTests :: TestTree
corruptionTests =
    testGroup
        "Malformed articles"
        [ testCase "a malformed article is corruption, and nothing is written" $
            forM_ ["title = ''", "title = CAST(x'ff' AS TEXT)", "revision = -1", "revision = 'bad'", "revision = 9223372036854775808", "created_at = NULL"] $ \assignment -> withBoth $ \connection owner -> do
                replaceArticles connection "SELECT * FROM article"
                SQL.execute connection ("UPDATE article SET " <> assignment <> " WHERE id = ?") (Only (valid (toArticleBytes articleIdentifier)))
                assertCorrupt connection owner
        , testCase "two articles with the same identifier are corruption, and nothing is written" . withBoth $ \connection owner -> do
            replaceArticles connection "SELECT * FROM article UNION ALL SELECT * FROM article"
            assertCorrupt connection owner
        , testCase "another malformed article doesn’t matter and stays as it is" $
            forM_ [("''", ""), ("CAST(x'ff' AS TEXT)", "FF")] $ \(title, bytes) -> withBoth $ \connection owner -> do
                SQL.execute_ connection "PRAGMA ignore_check_constraints = ON"
                SQL.execute_ connection ("UPDATE article SET title = " <> title <> " WHERE revision = 7")
                editArticle owner articleIdentifier (NewTitle newTitle :| []) 0 >>= (@?= Right Edited)
                SQL.query_ connection "SELECT hex(title) FROM article WHERE revision = 7" >>= (@?= [Only (bytes :: Text)])
        , testCase "a statement that changes no row is corruption" . withBoth $ \connection owner -> do
            SQL.execute_ connection "CREATE TRIGGER ignoring BEFORE UPDATE ON article BEGIN SELECT RAISE(IGNORE); END"
            editArticle owner articleIdentifier (NewTitle newTitle :| []) 0 >>= (@?= Left StoreCorrupt)
            storedArticles connection >>= assertSame bothArticles
        ]
  where
    assertCorrupt connection owner = do
        before <- totalChanges connection
        editArticle owner articleIdentifier (NewTitle newTitle :| []) 0 >>= (@?= Left StoreCorrupt)
        totalChanges connection >>= (@?= before)
        assertAutocommit connection

------------------------------------------------------------------------
-- Edits
------------------------------------------------------------------------

-- | A value that 'articleFixture' has, and another one.
data Values = Values {stored :: Change, new :: Change}

-- | The values of each kind of change, with the permission that it needs.
everyChange :: [(Permission, Values)]
everyChange =
    [ (ChangeTitles, Values (NewTitle (articleTitle article)) (NewTitle newTitle))
    , (ChangeTags, Values (NewTags (articleTags article)) (NewTags (tagsFrom "new")))
    , (ChangeReadState, Values (NewReadState (articleState article)) (NewReadState Read))
    ]
  where
    article = storedArticle articleFixture

newTitle :: Title
newTitle = titled "Changed title"

titled :: Text -> Title
titled = valid . mkTitle

tagsFrom :: Text -> Tags
tagsFrom = valid . parseTags

------------------------------------------------------------------------
-- Fixtures and assertions
------------------------------------------------------------------------

lastRevision :: Integer
lastRevision = toInteger (maxBound :: Int64)

assertArticle :: Connection -> StoredArticle -> Assertion
assertArticle connection expected = storedArticles connection >>= assertSame [expected] . filter ((== identifier) . articleId . storedArticle)
  where
    identifier = articleId (storedArticle expected)

totalChanges :: Connection -> IO [Only Int64]
totalChanges connection = SQL.query_ connection "SELECT total_changes()"
