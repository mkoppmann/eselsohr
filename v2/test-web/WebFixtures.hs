{- |
Module      : WebFixtures
Description : Real collections, in-process requests, and assertions for web tests

'withCollections' supplies a host with a fresh temporary collections directory, the system clock, and the random generator of the operating system, and 'newCollection' creates a collection in it through the production creation code, returning its identifier, file, and owner bearer text.
'addGrant', 'addArticle', 'addArticles', 'removeGrant', 'corruptArticle', 'exhaustRevision', and 'damage' change a collection directly through SQLite, outside the protected operations, to set up delegated grants, articles, revocations, malformed rows, articles at the last revision, and collections that no request can use.
'numberedArticle' makes articles for long lists.
'holdExclusive', 'holdWriteLock', and 'holdAfterFirstTransaction' lock a collection for an action, and 'clockWithSamples' is a clock that jumps between the transactions of one request.
'addLinks' fills a collection with links, and 'storedGrants' lists what each of its grants permits.

'application' is the one of the server with the public origin @https:\/\/eselsohr.example@, 'applicationWithTitles' the one of a server that can find the titles of pages, and 'runApplication' calls a WAI application in process and collects its status, headers, and body, so tests can exercise the whole application, including its middleware, without a listener.
'capturingMessages' supplies a sink for operator messages, while 'capturingStandardError' returns whatever the process writes there, also past this sink.

'viewOf' describes a grant without a Store, and 'renderedPage' renders a page for such a description from the articles in the scope of the grant.
'ownerPage' returns the page of the owner with all articles, 'withUnchangedPage' checks that an action doesn’t change it, and 'assertSameResponse', 'assertContains', and 'assertMissing' compare whole responses or search the HTML of a page.
-}
module WebFixtures
    ( -- * Collections
      Collection (..)
    , withCollections
    , newCollection
    , addGrant
    , ownerIdentifier
    , addLinks
    , storedGrants
    , unknownBearer
    , addArticle
    , addArticles
    , numberedArticle
    , anchorOf
    , removeGrant
    , corruptArticle
    , exhaustRevision
    , damage
    , holdExclusive
    , holdWriteLock
    , holdAfterFirstTransaction

      -- * Times
    , day
    , later
    , clockWithSamples

      -- * Requests
    , Exchange (..)
    , application
    , applicationWithTitles
    , runApplication
    , pageRequest
    , formRequest
    , ignoreMessages
    , capturingMessages
    , capturingStandardError

      -- * Pages
    , viewOf
    , viewAt
    , renderedPage
    , ownerPage
    , withUnchangedPage
    , assertSameResponse
    , assertContains
    , assertMissing

      -- * Values
    , only
    , search
    , valid
    ) where

import Bluefin.IO (effIO)
import Control.Exception (bracket)
import Control.Monad (when)
import Crypto.Random.Entropy (getEntropy)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, sort)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), addDays, fromGregorian, getCurrentTime)
import Data.Word (Word8)
import Database.SQLite.Simple (Connection, Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article (Article (..), Title, mkTag, mkTitle, newArticle)
import Eselsohr.Capability (GrantSnapshot (..), Permission (..), Permissions, Scope (..))
import Eselsohr.Config (PublicOrigin, parsePublicOrigin)
import Eselsohr.Fetch (PublicWeb (..))
import Eselsohr.Id (ArticleId, CapabilityId, CollectionId, parseArticleId, parseCapabilityId, renderArticleId)
import Eselsohr.Listing (Focus (..), Limits (..), View, mkSearchText)
import Eselsohr.Store (DescribedGrant (..), GrantView (..), Revised (..), grantView)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.Runtime.Turns (newTurns)
import Eselsohr.Store.SQLite.Bearer (bearerCollection, bearerHash, newBearer, parseBearer, renderBearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Create (createCollection)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, collectionPath, mkCollectionDirectory, withExistingCollection)
import Eselsohr.Web.Form (AddInput (..), AddProblem (..), rejectedArticle)
import Eselsohr.Web.Page (PageExtras (..), Readable (..), renderBearerPage)
import Eselsohr.Web.Server qualified as Server
import Eselsohr.WebUrl (WebUrl, parseWebUrl)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import ListingModel (listingOf)
import Network.HTTP.Types (ResponseHeaders, statusCode)
import Network.Wai (Application, Request, RequestBodyLength (..), defaultRequest, pathInfo, queryString, requestBodyLength, requestHeaders, requestMethod, responseHeaders, responseStatus, responseToStream, setRequestBodyChunks)
import Network.Wai.Internal (ResponseReceived (..))
import System.Directory (copyFile, doesFileExist, renameFile)
import System.IO (BufferMode (..), SeekMode (..), hClose, hSeek, hSetBuffering, stderr)
import System.IO.Temp (withSystemTempDirectory, withSystemTempFile)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, (@?=))

------------------------------------------------------------------------
-- Collections
------------------------------------------------------------------------

data Collection = Collection
    { collectionIdentifier :: CollectionId
    , collectionDirectory :: CollectionDirectory
    , ownerToken :: Text
    }

-- | Serve a fresh empty collections directory for one test.
withCollections :: (FilePath -> CollectionHost -> IO a) -> IO a
withCollections use = withSystemTempDirectory "eselsohr-web" $ \path -> do
    directory <- mkCollectionDirectory path >>= requireRight
    turns <- newTurns 100 5000000
    use path (CollectionHost directory (pure True) getCurrentTime getEntropy 5000 turns)

newCollection :: CollectionHost -> IO Collection
newCollection host = do
    let directory = hostDirectory host
    owner <- createCollection (hostRandomBytes host) directory >>= requireRight
    pure (Collection (bearerCollection owner) directory (renderBearer owner))

-- | Add a child of the root grant and return its bearer text; the seed byte determines its identifier and secret.
addGrant :: Collection -> Word8 -> Permissions -> Scope -> UTCTime -> IO Text
addGrant collection seed permissions scope deadline = do
    bearer <- requireRight (newBearer (collectionIdentifier collection) (ByteString.replicate 32 seed))
    identifier <- requireRight (fromCapabilityBytes (uuidBytes seed))
    root <- ownerIdentifier collection
    withDatabase collection $ \connection -> do
        let grant = StoredGrant (GrantSnapshot identifier (Just root) scope permissions (Just deadline) 1) (bearerHash bearer) Nothing
        (row, rows) <- requireRight (toGrantRows (collectionIdentifier collection) grant)
        SQL.execute connection "INSERT INTO capability (id, token_hash, parent_id, scope_article_id, expires_at, depth, petname) VALUES (?, ?, ?, ?, ?, ?, ?)" row
        SQL.executeMany connection "INSERT INTO capability_permission (capability_id, permission) VALUES (?, ?)" rows
    pure (renderBearer bearer)

-- | The identifier of the root grant, which no page shows.
ownerIdentifier :: Collection -> IO CapabilityId
ownerIdentifier collection = do
    roots <- withDatabase collection (`SQL.query_` "SELECT id FROM capability WHERE parent_id IS NULL")
    case roots of
        [Only bytes] -> requireRight (fromCapabilityBytes bytes)
        _ -> assertFailure "expected one root grant"

-- | Add this many links without permissions below the root grant, in one transaction.
addLinks :: Collection -> Int -> IO ()
addLinks collection count = withDatabase collection $ \connection -> SQL.execute connection statement (Only count)
  where
    statement = "WITH RECURSIVE number(value) AS (SELECT 1 UNION ALL SELECT value + 1 FROM number WHERE value < ?) INSERT INTO capability (id, token_hash, parent_id, expires_at, depth) SELECT unhex(substr(hex(randomblob(6)) || '4' || hex(randomblob(2)), 1, 16) || '8' || substr(hex(randomblob(8)), 1, 15)), randomblob(32), (SELECT id FROM capability WHERE parent_id IS NULL), 0, 1 FROM number"

-- | The stored names of the permissions of each grant, in an order that doesn’t depend on the identifiers.
storedGrants :: Collection -> IO [[Text]]
storedGrants collection = withDatabase collection $ \connection -> do
    identifiers <- SQL.query_ connection "SELECT id FROM capability" :: IO [Only ByteString]
    sort <$> mapM (fmap (map fromOnly) . SQL.query connection "SELECT permission FROM capability_permission WHERE capability_id = ? ORDER BY permission") identifiers

-- | A well-formed bearer of the collection whose secret belongs to no grant.
unknownBearer :: Collection -> IO Text
unknownBearer collection = renderBearer <$> requireRight (newBearer (collectionIdentifier collection) (ByteString.replicate 32 0xee))

-- | Add an unread article at revision zero.
addArticle :: Collection -> Text -> Text -> Text -> UTCTime -> IO ArticleId
addArticle collection identifierText titleText urlText created = do
    identifier <- requireRight (parseArticleId identifierText)
    title <- requireRight (mkTitle titleText)
    url <- requireRight (parseWebUrl urlText)
    addArticles collection [newArticle identifier title url created]
    pure identifier

-- | Add articles at revision zero in one transaction.
addArticles :: Collection -> [Article] -> IO ()
addArticles collection articles = do
    rows <- mapM (requireRight . toArticleRow . (`StoredArticle` 0)) articles
    withDatabase collection $ \connection -> SQL.withTransaction connection (mapM_ (insertArticleRow connection) rows)

-- | An unread article with this number in its identifier, title, and URL, added on this day.
numberedArticle :: Int -> Article
numberedArticle number = newArticle (valid (parseArticleId identifier)) (valid (mkTitle ("Article " <> shown))) (valid (parseWebUrl ("https://example.com/" <> shown))) (day (fromIntegral number))
  where
    identifier = "123e4567-e89b-42d3-a456-" <> Text.justifyRight 12 '0' shown
    shown = Text.show number

-- | The identifier of the element for a listed article, which is the last group of digits of its own.
anchorOf :: ArticleId -> Text
anchorOf = Text.takeWhileEnd (/= '-') . renderArticleId

-- | Add an article row whose title is not canonical, so reading it is corruption.
corruptArticle :: Collection -> Text -> UTCTime -> IO ()
corruptArticle collection identifierText created = do
    identifier <- requireRight (parseArticleId identifierText)
    title <- requireRight (mkTitle "Corrupt")
    url <- requireRight (parseWebUrl "https://example.com/corrupt")
    row <- requireRight (toArticleRow (StoredArticle (newArticle identifier title url created) 0))
    withDatabase collection $ \connection -> insertArticleRow connection row{rowTitle = " Corrupt "}

-- | Set an article to the largest stored revision.
exhaustRevision :: Collection -> ArticleId -> IO ()
exhaustRevision collection identifier = do
    bytes <- requireRight (toArticleBytes identifier)
    withDatabase collection $ \connection ->
        SQL.execute connection "UPDATE article SET revision = 9223372036854775807 WHERE id = ?" (Only bytes)

-- | Run a statement that makes the collection corrupt or unavailable.
damage :: Collection -> SQL.Query -> IO ()
damage collection statement = withDatabase collection (`SQL.execute_` statement)

-- | Delete the grant of a bearer, as a revocation does.
removeGrant :: Collection -> Text -> IO ()
removeGrant collection token = do
    bearer <- requireRight (parseBearer token)
    withDatabase collection $ \connection ->
        SQL.execute connection "DELETE FROM capability WHERE token_hash = ?" (Only (bearerHash bearer))

-- | Run an action while another connection holds an exclusive lock on the collection, which blocks readers and writers.
holdExclusive :: Collection -> IO a -> IO a
holdExclusive = holdTransaction "BEGIN EXCLUSIVE"

-- | Run an action while another connection holds the write lock of the collection, which blocks only writers.
holdWriteLock :: Collection -> IO a -> IO a
holdWriteLock = holdTransaction "BEGIN IMMEDIATE"

{- | Run an action with a host whose collection becomes locked exclusively when the first transaction, which must be a read, samples the clock.
The read lock of this transaction rules out an exclusive lock on the same file, so a locked copy replaces the file.
-}
holdAfterFirstTransaction :: Collection -> CollectionHost -> (CollectionHost -> IO a) -> IO a
holdAfterFirstTransaction collection host action = do
    copyFile path locked
    SQL.withConnection locked $ \holder -> do
        SQL.execute_ holder "BEGIN EXCLUSIVE"
        action host{hostClock = replace >> hostClock host}
  where
    path = collectionPath (collectionDirectory collection) (collectionIdentifier collection)
    locked = path <> ".locked"
    replace = doesFileExist locked >>= flip when (renameFile locked path)

holdTransaction :: SQL.Query -> Collection -> IO a -> IO a
holdTransaction begin collection action =
    SQL.withConnection (collectionPath (collectionDirectory collection) (collectionIdentifier collection)) $ \holder -> do
        SQL.execute_ holder begin
        result <- action
        SQL.execute_ holder "ROLLBACK"
        pure result

withDatabase :: Collection -> (Connection -> IO a) -> IO a
withDatabase collection use =
    withExistingCollection (collectionDirectory collection) (collectionIdentifier collection) use >>= requireRight

-- | Insert the row of an article with one for each of its tags.
insertArticleRow :: Connection -> ArticleRow -> IO ()
insertArticleRow connection row = do
    SQL.execute connection "INSERT INTO article (id, title, title_folded, url, state, created_at, revision) VALUES (?, ?, ?, ?, ?, ?, ?)" row
    SQL.executeMany connection "INSERT INTO article_tag (article_id, tag) VALUES (?, ?)" [(rowArticleId row, tag) | tag <- Text.splitOn ", " (rowTags row), not (Text.null tag)]

-- | 16 bytes of the seed with the UUIDv4 version and variant bits set.
uuidBytes :: Word8 -> ByteString
uuidBytes seed = ByteString.pack ([seed, seed, seed, seed, seed, seed, 0x40, seed, 0x80] <> replicate 7 seed)

requireRight :: (Show e) => Either e a -> IO a
requireRight = either (assertFailure . show) pure

------------------------------------------------------------------------
-- Times
------------------------------------------------------------------------

-- | Midnight this many days after the start of 2026.
day :: Integer -> UTCTime
day n = UTCTime (addDays n (fromGregorian 2026 1 1)) 0

-- | A deadline that no clock of the tests reaches.
later :: UTCTime
later = UTCTime (fromGregorian 2100 1 1) 0

-- | A clock that returns the first time for this many samples and the second time for all others.
clockWithSamples :: Int -> UTCTime -> UTCTime -> IO (IO UTCTime)
clockWithSamples count before after = do
    samples <- newIORef 0
    pure $ atomicModifyIORef' samples (\n -> (n + 1, if n < count then before else after))

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

data Exchange = Exchange
    { exchangeStatus :: Int
    , exchangeHeaders :: ResponseHeaders
    , exchangeBody :: ByteString
    }

-- | The application with the public origin of the tests, which can’t find titles.
application :: (Text -> IO ()) -> CollectionHost -> Application
application logMessage = Server.application testOrigin logMessage Nothing

-- | The same application with an action that finds the title of a page.
applicationWithTitles :: (WebUrl -> IO (Maybe Title)) -> CollectionHost -> Application
applicationWithTitles find' = Server.application testOrigin ignoreMessages (Just (\io -> PublicWeb (effIO io . find')))

testOrigin :: PublicOrigin
testOrigin = valid (parsePublicOrigin "https://eselsohr.example")

runApplication :: Application -> Request -> IO Exchange
runApplication app request = do
    result <- newIORef Nothing
    _ <- app request $ \response -> do
        body <- collectBody response
        writeIORef result (Just (Exchange (statusCode (responseStatus response)) (responseHeaders response) body))
        pure ResponseReceived
    readIORef result >>= maybe (assertFailure "the application did not respond") pure
  where
    collectBody response = do
        let (_, _, withBody) = responseToStream response
        chunks <- newIORef mempty
        withBody $ \stream -> stream (\chunk -> modifyIORef' chunks (<> chunk)) (pure ())
        LazyByteString.toStrict . toLazyByteString <$> readIORef chunks

-- | A GET request for the page of a bearer.
pageRequest :: Text -> Request
pageRequest token = defaultRequest{pathInfo = ["b", token]}

-- | A POST request to an action of a bearer with the given form body, delivered in one chunk.
formRequest :: Text -> Text -> ByteString -> IO Request
formRequest token action body = do
    remaining <- newIORef [body]
    let next = atomicModifyIORef' remaining $ \case
            chunk : rest -> (rest, chunk)
            [] -> ([], "")
    pure . setRequestBodyChunks next $
        defaultRequest
            { requestMethod = "POST"
            , pathInfo = ["b", token, action]
            , requestHeaders = [("Content-Type", "application/x-www-form-urlencoded")]
            , requestBodyLength = KnownLength (fromIntegral (ByteString.length body))
            }

ignoreMessages :: Text -> IO ()
ignoreMessages _ = pure ()

-- | A message sink and a way to read what it received.
capturingMessages :: IO (Text -> IO (), IO [Text])
capturingMessages = do
    messages <- newIORef []
    pure (\message -> atomicModifyIORef' messages (\logged -> (logged <> [message], ())), readIORef messages)

{- | Send standard error to a file while the action runs, and return what it received.
This redirects the whole process, so it relies on "Main" running one test at a time.
-}
capturingStandardError :: IO a -> IO (a, ByteString)
capturingStandardError action = withSystemTempFile "eselsohr-stderr" $ \_ file -> do
    result <- bracket (hDuplicate stderr <* redirect file) (\original -> redirect original >> hClose original) (const action)
    hSeek file AbsoluteSeek 0
    (result,) <$> ByteString.hGetContents file
  where
    -- Production writes to standard error without a buffer, which a redirected handle would have.
    redirect target = hDuplicateTo target stderr >> hSetBuffering stderr NoBuffering

------------------------------------------------------------------------
-- Pages
------------------------------------------------------------------------

-- | The description of a grant with these permissions, scope, and expiration at depth one, below which are three more.
viewOf :: Permissions -> Scope -> Maybe UTCTime -> GrantView
viewOf = viewAt 1

-- | The description of a grant like 'viewOf' at this depth.
viewAt :: Int -> Permissions -> Scope -> Maybe UTCTime -> GrantView
viewAt depth permissions scope deadline = grantView (GrantSnapshot identifier Nothing scope permissions deadline depth)
  where
    identifier = valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174001")

{- | The page of the bearer @token@ with this grant, whose scope contains the articles.
Like the handler, it lists the page of a rejected edit’s article instead of the view, and names the article of a stored URL.
-}
renderedPage :: PageExtras -> View -> GrantView -> [Revised Article] -> ByteString
renderedPage extras view grant articles = LazyByteString.toStrict (renderBearerPage "token" extras (DescribedGrant (day 0) grant) readable)
  where
    readable
        | ReadArticles `Set.notMember` viewPermissions grant = NothingReadable
        | otherwise = case viewScope grant of
            WholeCollection _ -> ReadableCollection (listingOf revisedValue articles view focus)
            OneArticle _ identifier -> ReadableArticle (find ((== identifier) . articleId . revisedValue) articles)
    focus
        | Just rejected <- extrasRejected extras = Just (ShowArticle (rejectedArticle rejected))
        | StoredUrl `elem` inputProblems (extrasInput extras) = Just (FindUrl (valid (parseWebUrl (Text.strip (inputUrl (extrasInput extras))))))
        | otherwise = Nothing

-- | The first page of all articles of the owner.
ownerPage :: CollectionHost -> Collection -> IO ByteString
ownerPage host owner = exchangeBody <$> runApplication (application ignoreMessages host) (pageRequest (ownerToken owner)){queryString = [("all", Nothing)]}

-- | The owner sees the same page before and after the action.
withUnchangedPage :: CollectionHost -> Collection -> IO a -> IO a
withUnchangedPage host owner action = do
    before <- ownerPage host owner
    result <- action
    ownerPage host owner >>= (@?= before)
    pure result

assertSameResponse :: Exchange -> Exchange -> Assertion
assertSameResponse expected response =
    (exchangeStatus response, exchangeHeaders response, exchangeBody response)
        @?= (exchangeStatus expected, exchangeHeaders expected, exchangeBody expected)

assertContains :: ByteString -> ByteString -> Assertion
assertContains html needle = assertBool ("missing " <> Char8.unpack needle) (needle `ByteString.isInfixOf` html)

assertMissing :: ByteString -> ByteString -> Assertion
assertMissing html needle = assertBool ("unexpected " <> Char8.unpack needle) . not $ needle `ByteString.isInfixOf` html

------------------------------------------------------------------------
-- Values
------------------------------------------------------------------------

-- | The limits that contain only a tag with this name.
only :: Text -> Limits
only name = Limits (Just (valid (mkTag name))) Nothing

-- | The limits that contain only a searched text.
search :: Text -> Limits
search = Limits Nothing . Just . valid . mkSearchText

-- | The value of a constructor whose input the test wrote itself.
valid :: (Show e) => Either e a -> a
valid = either (error . show) id
