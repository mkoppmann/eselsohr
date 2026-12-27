{- |
Module      : WebFixtures
Description : Real collections, in-process requests, and assertions for web tests

Except for 'newCollection', the functions for collections use SQLite directly, outside of the protected operations.
'runApplication' calls the whole application in process, including its middleware.
-}
module WebFixtures
    ( -- * Collections
      Collection (..)
    , withCollections
    , newCollection
    , addGrant
    , bearerNumbered
    , ownerIdentifier
    , addLinks
    , storedGrants
    , unknownBearer
    , addArticle
    , addArticles
    , numberedArticle
    , anchorOf
    , removeGrant
    , closeGrant
    , openGrant
    , limitGrant
    , corruptArticle
    , exhaustRevision
    , damage
    , holdExclusive
    , holdWriteLock
    , holdAfterFirstTransaction
    , overtakenAt
    , withDatabase

      -- * Times
    , day
    , later
    , clockWithSamples

      -- * Requests
    , Exchange (..)
    , application
    , applicationWithTitles
    , runApplication
    , answerOf
    , pageRequest
    , formRequest
    , ignoreMessages
    , capturingMessages
    , capturingStandardError

      -- * Pages
    , summaryOf
    , summaryAt
    , plainPage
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
import Eselsohr.Link (OpeningValue (..))
import Eselsohr.Listing (Focus (..), Limits (..), View, mkSearchText)
import Eselsohr.Store (DescribedGrant (..), GrantSummary (..), Revised (..), summarize)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.Runtime.Turns (newTurns)
import Eselsohr.Store.SQLite.Bearer (bearerCollection, bearerHash, newBearer, parseBearer, renderBearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Create (createCollection)
import Eselsohr.Store.SQLite.Holder (Holder (..))
import Eselsohr.Store.SQLite.Links (openLink)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, collectionPath, mkCollectionDirectory, withExistingCollection)
import Eselsohr.Web.BearerPage (Occasion (..), Readable (..), renderBearerPage)
import Eselsohr.Web.Form (AddInput (..), AddProblem (..), TitleRule (..), rejectedArticle)
import Eselsohr.Web.Server qualified as Server
import Eselsohr.WebUrl (WebUrl, parseWebUrl)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import GHC.Stack (HasCallStack)
import ListingModel (listingOf)
import Network.HTTP.Types (ResponseHeaders, statusCode)
import Network.Wai (Application, Request, RequestBodyLength (..), defaultRequest, pathInfo, queryString, requestBodyLength, requestHeaders, requestMethod, responseHeaders, responseStatus, responseToStream, setRequestBodyChunks)
import Network.Wai.Internal (ResponseReceived (..))
import Paths (filePath, osPath)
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

withCollections :: (FilePath -> CollectionHost -> IO a) -> IO a
withCollections use = withSystemTempDirectory "eselsohr-web" $ \path -> do
    directory <- mkCollectionDirectory (osPath path) >>= requireRight
    turns <- newTurns 100 5000000
    use path (CollectionHost directory (pure True) getCurrentTime getEntropy 5000 turns)

pathOf :: Collection -> FilePath
pathOf collection = filePath (collectionPath (collectionDirectory collection) (collectionIdentifier collection))

newCollection :: CollectionHost -> IO Collection
newCollection host = do
    let directory = hostDirectory host
    owner <- createCollection (hostRandomBytes host) directory >>= requireRight
    pure (Collection (bearerCollection owner) directory (renderBearer owner))

-- | Add a child of the root grant and return its bearer, which 'bearerNumbered' repeats; the number also determines its identifier.
addGrant :: Collection -> Word8 -> Permissions -> Scope -> UTCTime -> IO Text
addGrant collection seed permissions scope deadline = do
    let bearer = valid (newBearer (collectionIdentifier collection) (ByteString.replicate 32 seed))
    identifier <- requireRight (fromCapabilityBytes (uuidBytes seed))
    root <- ownerIdentifier collection
    withDatabase collection $ \connection -> do
        let grant = StoredGrant (GrantSnapshot identifier (Just root) scope permissions (Just deadline) 1 Nothing Nothing) (bearerHash bearer) Nothing
        (row, rows) <- requireRight (toGrantRows grant)
        SQL.execute connection "INSERT INTO capability (id, token_hash, parent_id, scope_article_id, expires_at, depth, petname, one_time, additions_left) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)" row
        SQL.executeMany connection "INSERT INTO capability_permission (capability_id, permission) VALUES (?, ?)" rows
    pure (bearerNumbered collection seed)

bearerNumbered :: Collection -> Word8 -> Text
bearerNumbered collection seed = renderBearer (valid (newBearer (collectionIdentifier collection) (ByteString.replicate 32 seed)))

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
unknownBearer collection = pure (bearerNumbered collection 0xee)

-- | Add an unread article at revision zero.
addArticle :: Collection -> Text -> Text -> Text -> UTCTime -> IO ArticleId
addArticle collection identifierText titleText urlText created = do
    identifier <- requireRight (parseArticleId identifierText)
    title <- requireRight (mkTitle titleText)
    url <- requireRight (parseWebUrl urlText)
    addArticles collection [newArticle identifier title url created]
    pure identifier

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

exhaustRevision :: Collection -> ArticleId -> IO ()
exhaustRevision collection identifier = do
    bytes <- requireRight (toArticleBytes identifier)
    withDatabase collection $ \connection ->
        SQL.execute connection "UPDATE article SET revision = 9223372036854775807 WHERE id = ?" (Only bytes)

-- | Run a statement that may also break the constraints of the schema.
damage :: Collection -> SQL.Query -> IO ()
damage collection statement = withDatabase collection $ \connection ->
    mapM_ (SQL.execute_ connection) ["PRAGMA ignore_check_constraints = ON", statement]

-- | Delete the grant of a bearer, as a revocation does.
removeGrant :: Collection -> Text -> IO ()
removeGrant collection token = do
    bearer <- requireRight (parseBearer token)
    withDatabase collection $ \connection ->
        SQL.execute connection "DELETE FROM capability WHERE token_hash = ?" (Only (bearerHash bearer))

-- | Turn the grant of a bearer into that of a one-time link that nobody has opened.
closeGrant :: Collection -> Text -> IO ()
closeGrant collection token = do
    bearer <- requireRight (parseBearer token)
    withDatabase collection $ \connection ->
        SQL.execute connection "UPDATE capability SET one_time = 'unopened' WHERE token_hash = ?" (Only (bearerHash bearer))

-- | Set how many additions the grant of a bearer has left.
limitGrant :: Collection -> Text -> Int -> IO ()
limitGrant collection token number = do
    bearer <- requireRight (parseBearer token)
    withDatabase collection $ \connection ->
        SQL.execute connection "UPDATE capability SET additions_left = ? WHERE token_hash = ?" (number, bearerHash bearer)

-- | Open the one-time link of a bearer and return its new one.
openGrant :: Collection -> Text -> IO Text
openGrant collection token = do
    bearer <- requireRight (parseBearer token)
    withDatabase collection (\connection -> openLink (Holder connection bearer getCurrentTime) (OpeningValue (ByteString.replicate 32 1))) >>= requireRight

-- | Lock out readers and writers during an action.
holdExclusive :: Collection -> IO a -> IO a
holdExclusive = holdTransaction "BEGIN EXCLUSIVE"

-- | Lock out only writers during an action.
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
    path = pathOf collection
    locked = path <> ".locked"
    replace = doesFileExist locked >>= flip when (renameFile locked path)

{- | Run two actions, the second of which begins with the state from before the first one.
Its host gets the state that the first one left when the transaction with this number samples the clock, which therefore still works on the previous file.
-}
overtakenAt :: Int -> Collection -> CollectionHost -> IO a -> (CollectionHost -> IO b) -> IO (a, b)
overtakenAt number collection host first' second' = do
    copyFile path before
    result <- first'
    renameFile path after
    renameFile before path

    samples <- newIORef 1
    let clock = do
            sample <- atomicModifyIORef' samples (\n -> (n + 1, n))
            when (sample == number) (renameFile after path)
            hostClock host
    (result,) <$> second' host{hostClock = clock}
  where
    path = pathOf collection
    before = path <> ".before"
    after = path <> ".after"

holdTransaction :: SQL.Query -> Collection -> IO a -> IO a
holdTransaction begin collection action =
    SQL.withConnection (pathOf collection) $ \holder -> do
        SQL.execute_ holder begin
        result <- action
        SQL.execute_ holder "ROLLBACK"
        pure result

withDatabase :: Collection -> (Connection -> IO a) -> IO a
withDatabase collection use =
    withExistingCollection (collectionDirectory collection) (collectionIdentifier collection) use >>= requireRight

insertArticleRow :: Connection -> ArticleRow -> IO ()
insertArticleRow connection row = do
    SQL.execute connection "INSERT INTO article (id, title, title_folded, url, state, created_at, revision) VALUES (?, ?, ?, ?, ?, ?, ?)" row
    SQL.executeMany connection "INSERT INTO article_tag (article_id, tag) VALUES (?, ?)" [(rowArticleId row, tag) | tag <- Text.splitOn ", " (rowTags row), not (Text.null tag)]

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

-- | A clock that shows the first time for this many samples, of which each transaction takes one, and then the second.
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

-- | The application of a server that can’t find titles.
application :: (Text -> IO ()) -> CollectionHost -> Application
application logMessage = Server.application testOrigin logMessage Nothing

applicationWithTitles :: (WebUrl -> IO (Maybe Title)) -> CollectionHost -> Application
applicationWithTitles find' = Server.application testOrigin ignoreMessages (Just (\io -> PublicWeb (effIO io . find')))

testOrigin :: PublicOrigin
testOrigin = valid (parsePublicOrigin "https://eselsohr.example")

runApplication :: (HasCallStack) => Application -> Request -> IO Exchange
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

-- | The answer of an application whose messages don’t matter.
answerOf :: CollectionHost -> Request -> IO Exchange
answerOf = runApplication . application ignoreMessages

pageRequest :: Text -> Request
pageRequest token = defaultRequest{pathInfo = ["b", token]}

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

capturingMessages :: IO (Text -> IO (), IO [Text])
capturingMessages = do
    messages <- newIORef []
    pure (\message -> atomicModifyIORef' messages (\logged -> (logged <> [message], ())), readIORef messages)

-- | This redirects the whole process, so it relies on "Main" running one test at a time.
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

-- | The description of a grant at depth one, below which are three more.
summaryOf :: Permissions -> Scope -> Maybe UTCTime -> GrantSummary
summaryOf = summaryAt 1

summaryAt :: Int -> Permissions -> Scope -> Maybe UTCTime -> GrantSummary
summaryAt depth permissions scope deadline = summarize (GrantSnapshot identifier Nothing scope permissions deadline depth Nothing Nothing)
  where
    identifier = valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174001")

-- | The page without a notice or a rejected submission, on which a new article needs a title.
plainPage :: (TitleRule, Occasion)
plainPage = (TitleRequired, Visited [])

{- | The page of the bearer @token@ with this grant, whose scope contains the articles, for a rule about the title of a new article and for an occasion.
Like the handler, it lists the page of a rejected edit’s article instead of the view, and names the article of a stored URL.
-}
renderedPage :: (TitleRule, Occasion) -> View -> GrantSummary -> [Revised Article] -> ByteString
renderedPage (titleRule, occasion) view grant articles = LazyByteString.toStrict (renderBearerPage "token" titleRule occasion (DescribedGrant (day 0) grant) readable)
  where
    readable
        | ReadArticles `Set.notMember` summaryPermissions grant = NothingReadable
        | otherwise = case summaryScope grant of
            WholeCollection -> ReadableCollection (listingOf revisedValue articles view focus)
            OneArticle identifier -> ReadableArticle (find ((== identifier) . articleId . revisedValue) articles)
    focus = case occasion of
        EditRejected edit -> Just (ShowArticle (rejectedArticle edit))
        AdditionRejected input StoredUrl -> Just (FindUrl (valid (parseWebUrl (Text.strip (inputUrl input)))))
        _ -> Nothing

ownerPage :: CollectionHost -> Collection -> IO ByteString
ownerPage host owner = exchangeBody <$> answerOf host (pageRequest (ownerToken owner)){queryString = [("all", Nothing)]}

withUnchangedPage :: CollectionHost -> Collection -> IO a -> IO a
withUnchangedPage host owner action = do
    before <- ownerPage host owner
    result <- action
    ownerPage host owner >>= (@?= before)
    pure result

assertSameResponse :: (HasCallStack) => Exchange -> Exchange -> Assertion
assertSameResponse expected response =
    (exchangeStatus response, exchangeHeaders response, exchangeBody response)
        @?= (exchangeStatus expected, exchangeHeaders expected, exchangeBody expected)

assertContains :: (HasCallStack) => ByteString -> ByteString -> Assertion
assertContains html needle = assertBool ("missing " <> Char8.unpack needle) (needle `ByteString.isInfixOf` html)

assertMissing :: (HasCallStack) => ByteString -> ByteString -> Assertion
assertMissing html needle = assertBool ("unexpected " <> Char8.unpack needle) . not $ needle `ByteString.isInfixOf` html

------------------------------------------------------------------------
-- Values
------------------------------------------------------------------------

only :: Text -> Limits
only name = Limits (Just (valid (mkTag name))) Nothing

search :: Text -> Limits
search = Limits Nothing . Just . valid . mkSearchText

-- | The value of a constructor whose input the test wrote itself.
valid :: (Show e) => Either e a -> a
valid = either (error . show) id
