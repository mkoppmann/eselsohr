{- |
Module      : Eselsohr.Store.SQLite.Articles
Description : Protected article reads, additions, edits, and deletions

'readArticles', 'listArticles', 'addArticle', 'changeTitle', 'changeReadState', and 'deleteArticle' operate on an existing collection connection, a presented bearer, and a trusted clock.
Each operation loads current grants, samples the clock once, and checks permissions inside its transaction.
The caller supplies the clock: the runtime passes the host clock, and tests pass fixed or controlled ones.

Each check produces a request that only this module can construct and that retains the exact checked inputs.
Its transaction parameter prevents a request from being used in a different transaction.

'listArticles' returns one page of the unread or of all articles with its surroundings, as "Eselsohr.Listing" describes them, and requires ReadArticles on the whole collection.
The database selects and orders the articles, so no others are loaded.

Both reads validate the stored values after their transaction has ended, because no other connection can commit a change before.
One malformed article among those that they return fails the whole read.

'addArticle' also takes the quota of articles for the collection and a generator of article identifiers, which it samples at most once inside its transaction; the runtime passes 'randomArticleId' with the random generator of the host, and tests pass fixed identifiers.
It requires AddArticles on the whole collection and inserts a new unread article at revision zero, created at the instant of its authorization truncated to the whole microseconds that storage keeps.
If the number of stored articles has reached the quota, it inserts nothing and returns 'CollectionFull' to every grant that may add, without comparing the URL with the stored ones, because the difference would name them.
If the collection already stores the article's canonical URL, it inserts nothing and changes no value.
It returns 'AlreadyStored' in this case only if the grant that authorized it has ReadArticles, and 'Accepted' otherwise, so the result cannot tell an add-only holder whether the URL was new.
It still writes the stored URL again, because a commit without a write is so much faster that its time would tell this.
A generated identifier that already exists is a primary-key collision and fails the transaction.

'deleteArticle' requires DeleteArticles on the article, but not ReadArticles.
It removes the article whatever its revision and contents are, and the schema removes the grants scoped to it with their descendants, which can include the presented grant.
It returns the same result if no such article exists, so a success tells a holder without ReadArticles nothing about an identifier.

Results include stored revisions alongside article values.
Title and read-state changes compare the submitted revision with storage; an edit that changes the article advances it once, while a matching no-op leaves it unchanged.
-}
module Eselsohr.Store.SQLite.Articles
    ( StoreError (..)

      -- * Reading articles
    , readArticles
    , runReadTransaction
    , checkRead
    , selectArticles

      -- * Listing articles
    , listArticles
    , checkList
    , selectListing

      -- * Adding articles
    , addArticle
    , randomArticleId

      -- * Changing titles
    , changeTitle
    , runWriteTransaction
    , checkTitleChange
    , writeTitle

      -- * Changing read states
    , changeReadState
    , checkReadStateChange
    , writeReadState

      -- * Deleting articles
    , deleteArticle
    , checkDeletion
    , removeArticle
    ) where

import Control.Monad (unless, when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.Set qualified as Set
import Data.Time (UTCTime (..), diffTimeToPicoseconds, picosecondsToDiffTime)
import Data.Traversable (for)
import Database.SQLite.Simple (Connection, Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article (Article, ArticleState, Title, articleId, newArticle, rename, setReadState)
import Eselsohr.Authorization (Operation (..))
import Eselsohr.Capability (GrantSnapshot (..), Permission (..), Scope (..))
import Eselsohr.Id (ArticleId)
import Eselsohr.Listing
import Eselsohr.Store (AddResult (..))
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Internal.Authority (authorize, authorizeAt)
import Eselsohr.Store.SQLite.Internal.Random (randomUuidBytes)
import Eselsohr.Store.SQLite.Internal.Transaction
import Eselsohr.WebUrl (WebUrl, renderWebUrl)
import Numeric.Natural (Natural)

------------------------------------------------------------------------
-- Reading articles
------------------------------------------------------------------------

type role ReadRequest nominal
newtype ReadRequest tx = ReadRequest Scope

readArticles :: Connection -> Bearer -> IO UTCTime -> Scope -> IO (Either StoreError [StoredArticle])
readArticles connection bearer clock scope =
    (>>= decodeArticles) <$> runReadTransaction connection bearer clock (checkRead scope >>= selectArticles)

checkRead :: Scope -> ReadTx tx (ReadRequest tx)
checkRead scope = do
    authorize (ReadArticlesIn scope)
    pure (ReadRequest scope)

-- | Select the rows of the checked request's scope, which 'readArticles' validates after the transaction.
selectArticles :: ReadRequest tx -> ReadTx tx [ArticleRow]
selectArticles (ReadRequest scope) = do
    TxContext connection _ _ <- askContext
    case scope of
        WholeCollection _ -> liftTxIO (SQL.query_ connection "SELECT id, title, url, state, created_at, revision FROM article")
        OneArticle _ identifier -> do
            bytes <- decoded (toArticleBytes identifier)
            liftTxIO (SQL.query connection "SELECT id, title, url, state, created_at, revision FROM article WHERE id = ? LIMIT 2" (Only bytes))

decodeArticles :: [ArticleRow] -> Either StoreError [StoredArticle]
decodeArticles rows = do
    articles <- first (const StoreCorrupt) $ traverse fromArticleRow rows
    distinct articles
    pure articles

-- | Reject articles with the same identifier.
distinct :: [StoredArticle] -> Either StoreError ()
distinct articles = unless (Set.size (Set.fromList (map (articleId . storedArticle) articles)) == length articles) (Left StoreCorrupt)

------------------------------------------------------------------------
-- Listing articles
------------------------------------------------------------------------

type role ListRequest nominal
data ListRequest tx = ListRequest View (Maybe Focus)

listArticles :: Connection -> Bearer -> IO UTCTime -> View -> Maybe Focus -> IO (Either StoreError (Listing StoredArticle))
listArticles connection bearer clock view focus =
    (>>= decodeListing) <$> runReadTransaction connection bearer clock (checkList view focus >>= selectListing)

checkList :: View -> Maybe Focus -> ReadTx tx (ListRequest tx)
checkList view focus = do
    TxContext _ bearer _ <- askContext
    authorize (ReadArticlesIn (WholeCollection (bearerCollection bearer)))
    pure (ListRequest view focus)

-- | Select the rows of the checked request's page, of the articles beside it, and of the article with its URL.
selectListing :: ListRequest tx -> ReadTx tx (Listing ArticleRow)
selectListing (ListRequest requested focus) = do
    sizes <- countArticles
    (view, found) <- case focus of
        Nothing -> pure (requested, Nothing)
        Just (ShowArticle identifier) -> do
            position <- decoded (toArticleBytes identifier) >>= locateArticle
            pure (maybe requested (viewAt (viewFilter requested)) position, Nothing)
        Just (FindUrl url) -> (,) requested <$> findArticle url

    let existing = existingView sizes view
    (before, articles, after) <- splitWindow (viewPage existing) <$> selectWindow sizes existing
    pure (Listing existing sizes before articles after found)

countArticles :: ReadTx tx Sizes
countArticles = do
    TxContext connection _ _ <- askContext
    counts <- liftTxIO (SQL.query_ connection "SELECT count(*) FILTER (WHERE state = 'unread'), count(*) FROM article")
    checked $ case counts of
        [(unread, total)] -> Right (Sizes unread total)
        _ -> Left StoreCorrupt

-- | The article with a URL and its page among all articles.
findArticle :: WebUrl -> ReadTx tx (Maybe (View, ArticleRow))
findArticle url = do
    TxContext connection _ _ <- askContext
    rows <- liftTxIO (SQL.query connection "SELECT id, title, url, state, created_at, revision FROM article WHERE url = ? LIMIT 2" (Only (renderWebUrl url)))
    stored <- checked (atMostOne rows)
    for stored $ \row -> do
        position <- locateArticle (rowArticleId row) >>= checked . maybe (Left StoreCorrupt) Right
        pure (viewAt Everything position, row)

-- | Count the articles before the one with this identifier, in the order of 'selectWindow'.
locateArticle :: ByteString -> ReadTx tx (Maybe Position)
locateArticle identifier = do
    TxContext connection _ _ <- askContext
    rows <- liftTxIO (SQL.query connection "SELECT CASE focus.state WHEN 'unread' THEN count(newer.rowid) FILTER (WHERE newer.state = 'unread') END, count(newer.rowid) FROM article AS focus LEFT JOIN article AS newer ON newer.created_at > focus.created_at OR (newer.created_at = focus.created_at AND newer.id < focus.id) WHERE focus.id = ? GROUP BY focus.rowid LIMIT 2" (Only identifier))
    checked (fmap (uncurry Position) <$> atMostOne rows)

-- | The only row of a query that can match one row, if there is one.
atMostOne :: [row] -> Either StoreError (Maybe row)
atMostOne = \case
    [] -> Right Nothing
    [row] -> Right (Just row)
    _ -> Left StoreCorrupt

{- | Select the page of a view and the articles beside it.
The inner query only selects the numbers of the rows, because the database would otherwise also read and sort the titles and URLs of articles that are on no returned page.
Any other number of rows than the sizes promise is corruption, and the outer limit keeps it small.
-}
selectWindow :: Sizes -> View -> ReadTx tx [ArticleRow]
selectWindow sizes view = do
    TxContext connection _ _ <- askContext
    let (skipped, selected) = pageWindow sizes view
    rows <- liftTxIO (SQL.query connection "SELECT id, title, url, state, created_at, revision FROM article WHERE rowid IN (SELECT rowid FROM article WHERE ? OR state = 'unread' ORDER BY created_at DESC, id LIMIT ? OFFSET ?) ORDER BY created_at DESC, id LIMIT ?" (viewFilter view == Everything, selected, skipped, selected + 1))
    checked $ unless (length rows == selected) (Left StoreCorrupt)
    pure rows

decodeListing :: Listing ArticleRow -> Either StoreError (Listing StoredArticle)
decodeListing rows = do
    listing <- first (const StoreCorrupt) (traverse fromArticleRow rows)
    distinct (toList (listingBefore listing) <> listingArticles listing <> toList (listingAfter listing))
    pure listing

------------------------------------------------------------------------
-- Adding articles
------------------------------------------------------------------------

type role AddRequest nominal
data AddRequest tx = AddRequest WebUrl Title UTCTime Disclosure

-- | Whether the result may say that the URL was already stored.
data Disclosure = Disclosed | Withheld

addArticle :: Connection -> Bearer -> IO UTCTime -> Natural -> IO ArticleId -> WebUrl -> Title -> IO (Either StoreError AddResult)
addArticle connection bearer clock quota generate url title =
    runWriteTransaction connection bearer clock $ do
        request <- checkAdd url title
        full <- hasReached quota
        if full then pure CollectionFull else writeArticle generate request

checkAdd :: WebUrl -> Title -> WriteTx tx (AddRequest tx)
checkAdd url title = do
    TxContext _ bearer _ <- askContext
    (acting, instant) <- authorizeAt (AddArticle (bearerCollection bearer))
    pure . AddRequest url title instant $ if ReadArticles `Set.member` grantPermissions acting then Disclosed else Withheld

-- | Whether the collection stores as many articles as the quota or more.
hasReached :: Natural -> WriteTx tx Bool
hasReached quota = do
    TxContext connection _ _ <- askContext
    counts <- liftTxIO (SQL.query_ connection "SELECT count(*) FROM article")
    checked $ case counts of
        [Only count] -> Right (count >= toInteger quota)
        _ -> Left StoreCorrupt

-- | URL, title, creation instant, and disclosure come only from this transaction's checked request.
writeArticle :: IO ArticleId -> AddRequest tx -> WriteTx tx AddResult
writeArticle generate (AddRequest url title instant disclosure) = do
    TxContext connection _ _ <- askContext
    identifier <- liftTxIO generate
    row <- decoded . toArticleRow $ StoredArticle (newArticle identifier title url (wholeMicroseconds instant)) 0
    -- A stored URL is replaced by itself, because a commit that writes nothing is much faster and would reveal it.
    stored <- liftTxIO (SQL.query connection "INSERT INTO article (id, title, url, state, created_at, revision) VALUES (?, ?, ?, ?, ?, ?) ON CONFLICT (url) DO UPDATE SET url = excluded.url RETURNING id" row)
    pure $ case disclosure of
        Disclosed | stored /= [Only (rowArticleId row)] -> AlreadyStored
        _ -> Accepted

-- | Drop the fraction of a microsecond that storage cannot represent.
wholeMicroseconds :: UTCTime -> UTCTime
wholeMicroseconds (UTCTime day time) = UTCTime day (picosecondsToDiffTime (diffTimeToPicoseconds time `div` 1000000 * 1000000))

-- | A UUIDv4 article identifier from the bytes of a random generator.
randomArticleId :: (Int -> IO ByteString) -> IO ArticleId
randomArticleId randomBytes = do
    bytes <- randomUuidBytes randomBytes
    either (const (fail "random bytes did not form a UUIDv4")) pure (fromArticleBytes bytes)

------------------------------------------------------------------------
-- Changing titles
------------------------------------------------------------------------

type role TitleChangeRequest nominal
data TitleChangeRequest tx = TitleChangeRequest ArticleId Title Integer

changeTitle :: Connection -> Bearer -> IO UTCTime -> ArticleId -> Title -> Integer -> IO (Either StoreError StoredArticle)
changeTitle connection bearer clock identifier title revision =
    runWriteTransaction connection bearer clock $ checkTitleChange identifier title revision >>= writeTitle

checkTitleChange :: ArticleId -> Title -> Integer -> WriteTx tx (TitleChangeRequest tx)
checkTitleChange identifier title revision = do
    TxContext _ bearer _ <- askContext
    authorize (RenameArticle (bearerCollection bearer) identifier)
    pure (TitleChangeRequest identifier title revision)

-- | Target, title, and expected revision come only from this transaction's checked request.
writeTitle :: TitleChangeRequest tx -> WriteTx tx StoredArticle
writeTitle (TitleChangeRequest identifier title expected) = storeEdit identifier expected (rename title)

------------------------------------------------------------------------
-- Changing read states
------------------------------------------------------------------------

type role ReadStateChangeRequest nominal
data ReadStateChangeRequest tx = ReadStateChangeRequest ArticleId ArticleState Integer

changeReadState :: Connection -> Bearer -> IO UTCTime -> ArticleId -> ArticleState -> Integer -> IO (Either StoreError StoredArticle)
changeReadState connection bearer clock identifier state revision =
    runWriteTransaction connection bearer clock $ checkReadStateChange identifier state revision >>= writeReadState

checkReadStateChange :: ArticleId -> ArticleState -> Integer -> WriteTx tx (ReadStateChangeRequest tx)
checkReadStateChange identifier state revision = do
    TxContext _ bearer _ <- askContext
    authorize (ChangeArticleReadState (bearerCollection bearer) identifier)
    pure (ReadStateChangeRequest identifier state revision)

-- | Target, state, and expected revision come only from this transaction's checked request.
writeReadState :: ReadStateChangeRequest tx -> WriteTx tx StoredArticle
writeReadState (ReadStateChangeRequest identifier state expected) = storeEdit identifier expected (setReadState state)

------------------------------------------------------------------------
-- Storing edits
------------------------------------------------------------------------

{- | Apply an edit of the title or read state to an article at the expected revision, and store the result if it differs.
This authorizes nothing, so only the functions that execute a checked request call it.
-}
storeEdit :: ArticleId -> Integer -> (Article -> Article) -> WriteTx tx StoredArticle
storeEdit identifier expected edit = do
    checked $ unless (expected >= 0 && expected <= maxRevision) (Left StoreInvalidRevision)

    TxContext connection _ _ <- askContext
    bytes <- decoded (toArticleBytes identifier)
    rows <- liftTxIO (SQL.query connection "SELECT id, title, url, state, created_at, revision FROM article WHERE id = ? LIMIT 2" (Only bytes))
    row <- checked $ case rows of
        [] -> Left StoreNotFound
        [value] -> Right value
        _ -> Left StoreCorrupt
    current <- decoded (fromArticleRow row)

    result <- checked (applyEdit edit expected current)
    when (result /= current) $ do
        updated <- decoded (toArticleRow result)
        let parameters = (rowTitle updated, rowState updated, rowRevision updated, bytes, rowRevision row)

        liftTxIO (SQL.execute connection "UPDATE article SET title = ?, state = ?, revision = ? WHERE id = ? AND revision = ?" parameters)
        count <- liftTxIO (SQL.changes connection)
        checked $ unless (count == 1) (Left StoreCorrupt)

    pure result

applyEdit :: (Article -> Article) -> Integer -> StoredArticle -> Either StoreError StoredArticle
applyEdit edit expected current
    | storedRevision current /= expected = Left StoreConflict
    | changed == storedArticle current = Right current
    | expected == maxRevision = Left StoreRevisionExhausted
    | otherwise = Right (StoredArticle changed (expected + 1))
  where
    changed = edit (storedArticle current)

maxRevision :: Integer
maxRevision = toInteger (maxBound :: Int64)

------------------------------------------------------------------------
-- Deleting articles
------------------------------------------------------------------------

type role DeletionRequest nominal
newtype DeletionRequest tx = DeletionRequest ArticleId

deleteArticle :: Connection -> Bearer -> IO UTCTime -> ArticleId -> IO (Either StoreError ())
deleteArticle connection bearer clock identifier =
    runWriteTransaction connection bearer clock $ checkDeletion identifier >>= removeArticle

checkDeletion :: ArticleId -> WriteTx tx (DeletionRequest tx)
checkDeletion identifier = do
    TxContext _ bearer _ <- askContext
    authorize (DeleteArticle (bearerCollection bearer) identifier)
    pure (DeletionRequest identifier)

-- | The target comes only from this transaction’s checked request, and the schema deletes the grants scoped to it.
removeArticle :: DeletionRequest tx -> WriteTx tx ()
removeArticle (DeletionRequest identifier) = do
    TxContext connection _ _ <- askContext
    bytes <- decoded (toArticleBytes identifier)
    liftTxIO (SQL.execute connection "DELETE FROM article WHERE id = ?" (Only bytes))
