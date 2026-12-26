{- |
Module      : Eselsohr.Store.SQLite.Articles
Description : Protected article reads, additions, edits, and deletions

Each operation loads the current grants, samples the clock once, and checks permissions inside its transaction.
Each check produces a request that only this module can construct, that retains the exact checked inputs, and whose transaction parameter keeps it from being used in another transaction.

'readArticle' and 'listArticles' validate the stored articles after their transaction has ended, because no other connection can commit a change before.
One malformed article among those that they return, also one with a malformed tag, fails the whole read, while the tags in use only leave out such a tag.

'addArticle' creates the article at the instant of its authorization truncated to the whole microseconds that storage keeps, and changes no article if the collection already stores the URL.
Without an addition left or at the quota, it returns 'LinkUsedUp' or 'CollectionFull' without comparing the URL with the stored ones, because different results would reveal them.
A stored URL gives 'AlreadyStored' only to a grant with ReadArticles, so the result can’t tell an add-only holder whether the URL was new.
Neither can the number of additions left, because every 'Accepted' addition decreases it.
'previewAddition' returns what 'addArticle' would return, after the same authorization but in a read transaction.

'deleteArticle' removes the article whatever its revision and contents are.
It returns the same result if no such article exists, because it doesn’t require ReadArticles.
The schema removes the grants scoped to it with their descendants, which can include the presented grant.

An edit with one change that the grant doesn’t permit changes nothing.
An edit fails at another revision than the stored one, which it advances once, unless the article stays the same.
-}
module Eselsohr.Store.SQLite.Articles
    ( StoreError (..)

      -- * Reading articles
    , readArticle
    , runReadTransaction
    , checkRead
    , selectArticle
    , articleColumns

      -- * Listing articles
    , listArticles
    , checkList
    , selectListing

      -- * Adding articles
    , previewAddition
    , addArticle
    , randomArticleId

      -- * Changing titles and tags
    , editArticle
    , runWriteTransaction
    , checkEdit
    , writeEdit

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
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text.Encoding (decodeUtf8')
import Data.Time (UTCTime)
import Data.Traversable (for)
import Database.SQLite.Simple (Connection, NamedParam (..), Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article (Article (..), ArticleState, Change (..), Tag, Title, applyChange, newArticle, renderTag, setReadState, tagList)
import Eselsohr.Authorization (Operation (..))
import Eselsohr.Capability (GrantSnapshot (..), Permission (..), Scope (..))
import Eselsohr.Id (ArticleId)
import Eselsohr.Listing
import Eselsohr.Store (AddResult (..))
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Internal.Authority (authorize, authorizeAll, authorizeAt)
import Eselsohr.Store.SQLite.Internal.Random (randomUuidBytes)
import Eselsohr.Store.SQLite.Internal.Transaction
import Eselsohr.WebUrl (WebUrl, renderWebUrl)
import Numeric.Natural (Natural)

------------------------------------------------------------------------
-- Reading articles
------------------------------------------------------------------------

type role ReadRequest nominal
newtype ReadRequest tx = ReadRequest ArticleId

readArticle :: Connection -> Bearer -> IO UTCTime -> ArticleId -> IO (Either StoreError (Maybe StoredArticle))
readArticle connection bearer clock identifier =
    (>>= decodeRow) <$> runReadTransaction connection bearer clock (checkRead identifier >>= selectArticle)
  where
    decodeRow = first (const StoreCorrupt) . traverse fromArticleRow

checkRead :: ArticleId -> ReadTx tx (ReadRequest tx)
checkRead identifier = do
    bearer <- askBearer
    authorize (ReadArticlesIn (OneArticle (bearerCollection bearer) identifier))
    pure (ReadRequest identifier)

selectArticle :: ReadRequest tx -> ReadTx tx (Maybe ArticleRow)
selectArticle (ReadRequest identifier) = decoded (toArticleBytes identifier) >>= selectRow

-- | This authorizes nothing, so only the functions that execute a checked request call it.
selectRow :: ByteString -> Tx mode tx (Maybe ArticleRow)
selectRow identifier = do
    rows <- reading $ \connection -> SQL.query connection (articleColumns <> " WHERE id = ? LIMIT 2") (Only identifier)
    checked (atMostOne rows)

-- | The tags are joined like those of 'Eselsohr.Article.renderTags', so the decoded article shows whether each of them is valid.
articleColumns :: SQL.Query
articleColumns = "SELECT id, title, url, (SELECT coalesce(group_concat(tag, ', ' ORDER BY tag), '') FROM article_tag WHERE article_id = article.id), state, created_at, revision FROM article"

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
    bearer <- askBearer
    authorize (ReadArticlesIn (WholeCollection (bearerCollection bearer)))
    pure (ListRequest view focus)

selectListing :: ListRequest tx -> ReadTx tx (Listing ArticleRow)
selectListing (ListRequest requested focus) = do
    (view, found) <- case focus of
        Nothing -> pure (requested, Nothing)
        Just (ShowArticle identifier) -> do
            position <- decoded (toArticleBytes identifier) >>= locateArticle (viewLimits requested)
            pure (maybe requested (viewAt requested) position, Nothing)
        Just (FindUrl url) -> (,) requested <$> findArticle url

    (sizes, total) <- countArticles (viewLimits view)
    tags <- selectTags
    let existing = existingView sizes view
    (before, articles, after) <- splitWindow (viewPage existing) <$> selectWindow sizes existing
    pure (Listing existing sizes total tags before articles after found)

{- | The condition that the article in a table of this name is within the limits, each of which may be NULL.
SQLite looks up the articles with the tag once for each place of the condition in a statement, and not for each row.
A canonical URL is ASCII, whose letters are all that @lower@ knows, and the length of the searched part bounds the time.
-}
within :: SQL.Query -> SQL.Query
within table = "((:tag IS NULL OR " <> table <> ".id IN (SELECT article_id FROM article_tag WHERE tag = :tag)) AND (:text IS NULL OR instr(" <> table <> ".title_folded, :text) OR instr(lower(substr(" <> table <> ".url, 1, 500)), :text)))"

limitParameters :: Limits -> [NamedParam]
limitParameters (Limits tag text) = [":tag" := fmap renderTag tag, ":text" := fmap (foldText . renderSearchText) text]

countArticles :: Limits -> ReadTx tx (Sizes, Int)
countArticles limits = do
    counts <- reading $ \connection -> SQL.queryNamed connection ("SELECT count(*) FILTER (WHERE state = 'unread'), count(*), (SELECT count(*) FROM article) FROM article WHERE " <> within "article") (limitParameters limits)
    checked $ case counts of
        [(unread, listed, total)] -> Right (Sizes unread listed, total)
        _ -> Left StoreCorrupt

{- | The most used tags, without malformed ones, whose places among them stay empty.
They are read as bytes that may be missing, because a damaged file can contain NULL or a text that isn’t UTF-8, either of which would fail the whole query.
-}
selectTags :: ReadTx tx (Set Tag)
selectTags = do
    rows <- reading (`SQL.query_` "SELECT CAST(tag AS BLOB) FROM article_tag GROUP BY tag ORDER BY count(*) DESC, tag LIMIT 200")
    pure (Set.fromList [tag | Only (Just bytes) <- rows, Right text <- [decodeUtf8' bytes], Right tag <- [fromTagText text]])

findArticle :: WebUrl -> ReadTx tx (Maybe (View, ArticleRow))
findArticle url = do
    rows <- reading $ \connection -> SQL.query connection (articleColumns <> " WHERE url = ? LIMIT 2") (Only (renderWebUrl url))
    stored <- checked (atMostOne rows)
    for stored $ \row -> do
        position <- locateArticle noLimits (rowArticleId row) >>= checked . maybe (Left StoreCorrupt) Right
        pure (viewAt (unlimited Everything 1) position, row)

{- | Count the articles before the one with this identifier, in the order of 'selectWindow' and within the limits.
The unread and the read ones are counted apart, so that SQLite looks for the text once in each article.
The operators with @IS@ keep a missing state or folded title in a damaged file from moving other articles or failing the query.
-}
locateArticle :: Limits -> ByteString -> ReadTx tx (Maybe Position)
locateArticle limits identifier = do
    let before state = "count(newer.rowid) FILTER (WHERE newer.state " <> state <> " 'unread' AND " <> within "newer" <> ")"
    rows <- reading $ \connection -> SQL.queryNamed connection ("SELECT focus.state = 'unread', " <> within "focus" <> " IS TRUE, " <> before "IS" <> ", " <> before "IS NOT" <> ", count(newer.rowid) FROM article AS focus LEFT JOIN article AS newer ON newer.created_at > focus.created_at OR (newer.created_at = focus.created_at AND newer.id < focus.id) WHERE focus.id = :id GROUP BY focus.rowid LIMIT 2") ((":id" := identifier) : limitParameters limits)
    checked (fmap position <$> atMostOne rows)
  where
    position (isUnread, isListed, unread, others, total) =
        Position
            { positionUnread = if isUnread && isListed then Just unread else Nothing
            , positionAll = if isListed then Just (unread + others) else Nothing
            , positionTotal = total
            }

atMostOne :: [row] -> Either StoreError (Maybe row)
atMostOne = \case
    [] -> Right Nothing
    [row] -> Right (Just row)
    _ -> Left StoreCorrupt

{- | Select the page of a view and the articles beside it.
The inner query only selects the numbers of the rows, because the database would otherwise also sort the titles and URLs of articles that are on no returned page.
Any other number of rows than the sizes promise is corruption, and the outer limit keeps it small.
-}
selectWindow :: Sizes -> View -> ReadTx tx [ArticleRow]
selectWindow sizes view = do
    let (skipped, selected) = pageWindow sizes view
        listed = "SELECT rowid FROM article WHERE (:all OR state = 'unread') AND " <> within "article" <> " ORDER BY created_at DESC, id LIMIT :selected OFFSET :skipped"
    rows <- reading $ \connection -> SQL.queryNamed connection (articleColumns <> " WHERE rowid IN (" <> listed <> ") ORDER BY created_at DESC, id LIMIT :selected + 1") ([":all" := (viewFilter view == Everything), ":selected" := selected, ":skipped" := skipped] <> limitParameters (viewLimits view))
    checked $ unless (length rows == selected) (Left StoreCorrupt)
    pure rows

decodeListing :: Listing ArticleRow -> Either StoreError (Listing StoredArticle)
decodeListing rows = do
    listing <- first (const StoreCorrupt) (traverse fromArticleRow rows)
    let articles = toList (listingBefore listing) <> listingArticles listing <> toList (listingAfter listing)
    unless (Set.size (Set.fromList (map (articleId . storedArticle) articles)) == length articles) (Left StoreCorrupt)
    pure listing

------------------------------------------------------------------------
-- Adding articles
------------------------------------------------------------------------

type role PreviewRequest nominal

-- | The grant is the acting one.
data PreviewRequest tx = PreviewRequest WebUrl GrantSnapshot

previewAddition :: Connection -> Bearer -> IO UTCTime -> Natural -> WebUrl -> IO (Either StoreError AddResult)
previewAddition connection bearer clock quota url =
    runReadTransaction connection bearer clock $ do
        request@(PreviewRequest _ acting) <- checkPreview url
        refused <- refusal quota acting
        maybe (expectResult request) pure refused

checkPreview :: WebUrl -> ReadTx tx (PreviewRequest tx)
checkPreview url = do
    bearer <- askBearer
    (acting, _) <- authorizeAt (AddArticle (bearerCollection bearer))
    pure (PreviewRequest url acting)

-- | Look for the URL only if the result may say that it is stored, because the time of the query would reveal it otherwise.
expectResult :: PreviewRequest tx -> ReadTx tx AddResult
expectResult (PreviewRequest url acting)
    | mayLearn acting = do
        stored <- reading (\connection -> SQL.query connection "SELECT id FROM article WHERE url = ? LIMIT 1" (Only (renderWebUrl url))) :: ReadTx tx [Only ByteString]
        pure (if null stored then Accepted else AlreadyStored)
    | otherwise = pure Accepted

type role AddRequest nominal

-- | The time is that of the check, and the grant the acting one.
data AddRequest tx = AddRequest WebUrl Title UTCTime GrantSnapshot

addArticle :: Connection -> Bearer -> IO UTCTime -> Natural -> IO ArticleId -> WebUrl -> Title -> IO (Either StoreError AddResult)
addArticle connection bearer clock quota generate url title =
    runWriteTransaction connection bearer clock $ do
        request@(AddRequest _ _ _ acting) <- checkAdd url title
        refused <- refusal quota acting
        maybe (writeArticle generate request) pure refused

checkAdd :: WebUrl -> Title -> WriteTx tx (AddRequest tx)
checkAdd url title = do
    bearer <- askBearer
    (acting, instant) <- authorizeAt (AddArticle (bearerCollection bearer))
    pure (AddRequest url title instant acting)

-- | Whether the grant may learn that a URL is stored.
mayLearn :: GrantSnapshot -> Bool
mayLearn acting = ReadArticles `Set.member` grantPermissions acting

-- | The result of an addition that is refused whatever its URL is.
refusal :: Natural -> GrantSnapshot -> Tx mode tx (Maybe AddResult)
refusal quota acting
    | grantAdditionsLeft acting == Just 0 = pure (Just LinkUsedUp)
    | otherwise = do
        counts <- reading (`SQL.query_` "SELECT count(*) FROM article")
        checked $ case counts of
            [Only count] -> Right (if count >= toInteger quota then Just CollectionFull else Nothing)
            _ -> Left StoreCorrupt

writeArticle :: IO ArticleId -> AddRequest tx -> WriteTx tx AddResult
writeArticle generate (AddRequest url title instant acting) = do
    identifier <- liftTxIO generate
    row <- decoded . toArticleRow $ StoredArticle (newArticle identifier title url (wholeMicroseconds instant)) 0
    -- A stored URL is replaced by itself, because a commit that writes nothing is much faster and would reveal it.
    stored <- writing $ \connection -> SQL.query connection "INSERT INTO article (id, title, title_folded, url, state, created_at, revision) VALUES (?, ?, ?, ?, ?, ?, ?) ON CONFLICT (url) DO UPDATE SET url = excluded.url RETURNING id" row
    if mayLearn acting && stored /= [Only (rowArticleId row)]
        then pure AlreadyStored
        else Accepted <$ countAddition acting

countAddition :: GrantSnapshot -> WriteTx tx ()
countAddition acting = when (isJust (grantAdditionsLeft acting)) $ do
    identifier <- decoded (toCapabilityBytes (grantId acting))
    updateRow "UPDATE capability SET additions_left = additions_left - 1 WHERE id = ?" (Only identifier)

randomArticleId :: (Int -> IO ByteString) -> IO ArticleId
randomArticleId randomBytes = do
    bytes <- randomUuidBytes randomBytes
    either (const (fail "random bytes did not form a UUIDv4")) pure (fromArticleBytes bytes)

------------------------------------------------------------------------
-- Changing titles and tags
------------------------------------------------------------------------

type role EditRequest nominal
data EditRequest tx = EditRequest ArticleId (NonEmpty Change) Integer

editArticle :: Connection -> Bearer -> IO UTCTime -> ArticleId -> NonEmpty Change -> Integer -> IO (Either StoreError StoredArticle)
editArticle connection bearer clock identifier changes revision =
    runWriteTransaction connection bearer clock $ checkEdit identifier changes revision >>= writeEdit

checkEdit :: ArticleId -> NonEmpty Change -> Integer -> WriteTx tx (EditRequest tx)
checkEdit identifier changes revision = do
    bearer <- askBearer
    authorizeAll (operation (bearerCollection bearer) <$> changes)
    pure (EditRequest identifier changes revision)
  where
    operation collection = \case
        NewTitle _ -> RenameArticle collection identifier
        NewTags _ -> TagArticle collection identifier

writeEdit :: EditRequest tx -> WriteTx tx StoredArticle
writeEdit (EditRequest identifier changes expected) = storeEdit identifier expected (\article -> foldl' (flip applyChange) article changes)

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
    bearer <- askBearer
    authorize (ChangeArticleReadState (bearerCollection bearer) identifier)
    pure (ReadStateChangeRequest identifier state revision)

writeReadState :: ReadStateChangeRequest tx -> WriteTx tx StoredArticle
writeReadState (ReadStateChangeRequest identifier state expected) = storeEdit identifier expected (setReadState state)

------------------------------------------------------------------------
-- Storing edits
------------------------------------------------------------------------

-- | This authorizes nothing, so only the functions that execute a checked request call it.
storeEdit :: ArticleId -> Integer -> (Article -> Article) -> WriteTx tx StoredArticle
storeEdit identifier expected edit = do
    checked $ unless (expected >= 0 && expected <= maxRevision) (Left StoreInvalidRevision)

    bytes <- decoded (toArticleBytes identifier)
    row <- selectRow bytes >>= checked . maybe (Left StoreNotFound) Right
    current <- decoded (fromArticleRow row)

    result <- checked (applyEdit edit expected current)
    when (result /= current) $ do
        updated <- decoded (toArticleRow result)
        let parameters = (rowTitle updated, foldText (rowTitle updated), rowState updated, rowRevision updated, bytes, rowRevision row)

        updateRow "UPDATE article SET title = ?, title_folded = ?, state = ?, revision = ? WHERE id = ? AND revision = ?" parameters
        when (tagsOf result /= tagsOf current) . writing $ \connection -> do
            SQL.execute connection "DELETE FROM article_tag WHERE article_id = ?" (Only bytes)
            SQL.executeMany connection "INSERT INTO article_tag (article_id, tag) VALUES (?, ?)" [(bytes, renderTag tag) | tag <- tagsOf result]

    pure result
  where
    tagsOf = tagList . articleTags . storedArticle

-- | Update one row that the transaction has read before, so any other number of changed rows is corruption.
updateRow :: (SQL.ToRow parameters) => SQL.Query -> parameters -> WriteTx tx ()
updateRow statement parameters = do
    count <- writing $ \connection -> SQL.execute connection statement parameters >> SQL.changes connection
    checked $ unless (count == 1) (Left StoreCorrupt)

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
    bearer <- askBearer
    authorize (DeleteArticle (bearerCollection bearer) identifier)
    pure (DeletionRequest identifier)

removeArticle :: DeletionRequest tx -> WriteTx tx ()
removeArticle (DeletionRequest identifier) = do
    bytes <- decoded (toArticleBytes identifier)
    writing $ \connection -> SQL.execute connection "DELETE FROM article WHERE id = ?" (Only bytes)
