{- |
Module      : Holders
Description : People with a link, what they send to the server, and what they get back

A t'Holder' uses a link on a server that runs in the process of the test and has real collections.
The functions that prepare a collection write to its file without the policy, so a test can begin with any links and articles.

> withOwner $ \owner -> do
>     reader <- addLink owner (permitting [ReadArticles]){until = day 3}
>     submit reader "add" [("url", "https://example.com/")] >>= assertDenied
-}
module Holders
    ( Holder (..)
    , withOwner
    , newOwner
    , anotherOwner
    , stranger
    , at
    , withClock
    , withTitles
    , serverOf
    , messageAbout

      -- * Links
    , Link (..)
    , permitting
    , called
    , unopened
    , everything
    , allBut
    , addLink
    , addLinks
    , removeLink
    , openLink
    , linkOf
    , secretOf

      -- * Articles
    , article
    , tagged
    , identifierOf
    , store
    , withDatabase

      -- * Requests
    , open
    , openAt
    , submit
    , submitBody
    , formTo
    , requestTo
    , respond
    , pageOf

      -- * Assertions
    , assertStatus
    , assertRedirect
    , assertDenied
    , assertBusy
    , contains
    , lacks
    , unchanged
    ) where

import Assertions (requireJust, requireRight, valid)
import Control.Monad (forM, forM_)
import Data.Bifunctor (bimap)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List ((\\))
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime, getCurrentTime)
import Database (statement, withTransaction)
import Eselsohr.Article (Article (..), Title, mkTitle, parseTags, renderTag, retag, tagList)
import Eselsohr.Capability (GrantSnapshot (..), OneTime (..), Permission, Scope (..))
import Eselsohr.Id (CollectionId, parseCapabilityId, renderArticleId, renderCapabilityId, renderCollectionId)
import Eselsohr.Link (OpeningValue (..))
import Eselsohr.SQLite (Connection, Only (..), Value)
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.SQLite.Bearer (bearerCollection, bearerHash, newBearer, parseBearer, renderBearer)
import Eselsohr.Store.SQLite.Codec (ArticleRow (..), GrantRow (..), StoredArticle (..), StoredGrant (..), fromCapabilityBytes, toArticleRow, toGrantRow)
import Eselsohr.Store.SQLite.Create (createCollection)
import Eselsohr.Store.SQLite.Holder qualified as SQLite
import Eselsohr.Store.SQLite.Links qualified as Links
import Eselsohr.Store.SQLite.Open (withExistingCollection)
import Eselsohr.Web.Route (route)
import Eselsohr.WebUrl (WebUrl)
import GHC.Stack (HasCallStack)
import Markup (Node, parsePage)
import Network.HTTP.Types (decodePath, renderSimpleQuery)
import Network.Wai (Application, Request (..), defaultRequest)
import Numeric.Natural (Natural)
import Test.Tasty.HUnit (Assertion, assertBool, (@?=))
import Text.Printf (printf)
import WebFixtures
import Prelude hiding (until)

data Holder = Holder
    { bearerOf :: Text
    , collectionOf :: CollectionId
    , hostOf :: CollectionHost
    -- ^ The clock, the quota, and the directory of the server.
    , titleFor :: Maybe (WebUrl -> IO (Maybe Title))
    -- ^ How the server finds titles, if it can.
    , logMessage :: Text -> IO ()
    , logged :: IO [Text]
    -- ^ The messages for the operator that the requests of the owner and of everyone with a link below have caused.
    }

-- | The owner of the only collection.
withOwner :: (Holder -> IO a) -> IO a
withOwner use = withCollections $ \_ host -> newOwner host >>= use

-- | The owner of a new collection, on a server that can’t find titles.
newOwner :: CollectionHost -> IO Holder
newOwner host = do
    bearer <- createCollection (hostRandomBytes host) (hostDirectory host) >>= requireRight
    uncurry (Holder (renderBearer bearer) (bearerCollection bearer) host Nothing) <$> capturingMessages

-- | The owner of another collection on the same server.
anotherOwner :: Holder -> IO Holder
anotherOwner = newOwner . hostOf

-- | Someone who knows the identifier of the collection, but guesses the secret.
stranger :: Holder -> Holder
stranger holder = holder{bearerOf = renderBearer (valid (newBearer (collectionOf holder) (ByteString.replicate 32 0xee)))}

-- | The same person at another time.
at :: Holder -> UTCTime -> Holder
at holder = withClock holder . pure

withClock :: Holder -> IO UTCTime -> Holder
withClock holder clock = holder{hostOf = (hostOf holder){hostClock = clock}}

-- | The same person on a server that finds titles with this function.
withTitles :: (WebUrl -> IO (Maybe Title)) -> Holder -> Holder
withTitles find holder = holder{titleFor = Just find}

serverOf :: Holder -> Application
serverOf holder = applicationFinding (titleFor holder) (logMessage holder) (hostOf holder)

-- | A message for the operator about the collection, such as @messageAbout owner "is unavailable"@.
messageAbout :: Holder -> Text -> Text
messageAbout holder problem = "Collection " <> renderCollectionId (collectionOf holder) <> " " <> problem <> "."

------------------------------------------------------------------------
-- Links
------------------------------------------------------------------------

data Link = Link
    { name :: Maybe Text
    , permissions :: [Permission]
    , onlyFor :: Maybe Article
    , until :: UTCTime
    , oneTime :: Maybe OneTime
    , additionsLeft :: Maybe Natural
    }

-- | A usual link to the whole collection that doesn’t expire during a test.
permitting :: [Permission] -> Link
permitting chosen = Link Nothing chosen Nothing later Nothing Nothing

called :: Text -> Link -> Link
called chosen link = link{name = Just chosen}

-- | The same as a one-time link that nobody has opened.
unopened :: Link -> Link
unopened link = link{oneTime = Just Unopened}

everything :: [Permission]
everything = [minBound .. maxBound]

allBut :: [Permission] -> [Permission]
allBut = (everything \\)

-- | Store a link below that of the holder, even one that the holder couldn’t issue.
addLink :: Holder -> Link -> IO Holder
addLink holder link = do
    [added] <- addLinks holder [link]
    pure added

addLinks :: Holder -> [Link] -> IO [Holder]
addLinks holder links = withDatabase holder $ \connection -> do
    [(bytes, depth)] <- SQL.query connection "SELECT id, depth FROM capability WHERE token_hash = ?" (Only (hashOf holder))
    parent <- requireRight (fromCapabilityBytes bytes)
    withTransaction connection . forM links $ \link -> do
        bearer <- random 32 >>= requireJust . newBearer collection
        identifier <- random 6 >>= requireJust . parseCapabilityId . ("123e4567-e89b-42d3-a456-" <>) . Text.pack . concatMap (printf "%02x") . ByteString.unpack
        let scope = maybe WholeCollection (OneArticle . articleId) (onlyFor link)
            grant = GrantSnapshot identifier (Just parent) scope (Set.fromList (permissions link)) (Just (until link)) (depth + 1) (oneTime link) (additionsLeft link)
        row <- requireRight (toGrantRow (StoredGrant grant (bearerHash bearer) (name link)))
        SQL.execute connection "INSERT INTO capability (id, token_hash, parent_id, scope_article_id, expires_at, depth, petname, one_time, additions_left) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)" row
        SQL.executeMany connection "INSERT INTO capability_permission (capability_id, permission) VALUES (?, ?)" [(rowGrantId row, permission) | permission <- rowPermissions row]
        pure holder{bearerOf = renderBearer bearer}
  where
    collection = collectionOf holder
    random = hostRandomBytes (hostOf holder)

-- | Delete a link and those below it, as a revocation does.
removeLink :: Holder -> IO ()
removeLink holder = withDatabase holder $ \connection -> SQL.execute connection "DELETE FROM capability WHERE token_hash = ?" (Only (hashOf holder))

-- | The same person after opening a one-time link.
openLink :: Holder -> IO Holder
openLink holder = do
    opened <- withDatabase holder $ \connection -> Links.openLink (SQLite.newHolder connection (valid (parseBearer (bearerOf holder))) getCurrentTime) (OpeningValue (ByteString.replicate 32 1))
    (\bearer -> holder{bearerOf = bearer}) <$> requireRight opened

-- | The identifier of the holder’s link, by which the holders of the links above it name it.
linkOf :: Holder -> IO Text
linkOf holder = do
    [Only bytes] <- withDatabase holder $ \connection -> SQL.query connection "SELECT id FROM capability WHERE token_hash = ?" (Only (hashOf holder))
    renderCapabilityId <$> requireRight (fromCapabilityBytes bytes)

hashOf :: Holder -> ByteString
hashOf = bearerHash . valid . parseBearer . bearerOf

secretOf :: Holder -> Text
secretOf = Text.takeWhileEnd (/= '.') . bearerOf

------------------------------------------------------------------------
-- Articles
------------------------------------------------------------------------

-- | An unread article with this title, whose number determines its identifier, its URL, and the day on which it was added.
article :: Int -> Text -> Article
article number title = (numberedArticle number){articleTitle = valid (mkTitle title)}

-- | The article with these tags, separated by commas.
tagged :: Text -> Article -> Article
tagged = retag . valid . parseTags

identifierOf :: Article -> Text
identifierOf = renderArticleId . articleId

-- | Store the articles as new ones.
store :: Holder -> [Article] -> IO ()
store holder articles = withDatabase holder $ \connection ->
    withTransaction connection . forM_ articles $ \added -> do
        row <- requireRight (toArticleRow (StoredArticle added 0))
        SQL.execute connection "INSERT INTO article (id, title, title_folded, url, state, created_at, revision) VALUES (?, ?, ?, ?, ?, ?, ?)" row
        SQL.executeMany connection "INSERT INTO article_tag (article_id, tag) VALUES (?, ?)" [(rowArticleId row, renderTag tag) | tag <- tagList (articleTags added)]

withDatabase :: Holder -> (Connection -> IO a) -> IO a
withDatabase holder use = withExistingCollection (hostDirectory (hostOf holder)) (collectionOf holder) use >>= requireRight

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

open :: (HasCallStack) => Holder -> IO Exchange
open holder = openAt holder ""

{- | Open a page of the holder, whose address continues that of the link.

> openAt holder "/links?page=2"
-}
openAt :: (HasCallStack) => Holder -> Text -> IO Exchange
openAt holder rest = respondAt holder (requestTo holder rest)

{- | Send a form of the holder.

> submit holder "add" [("url", "https://example.com/")]
-}
submit :: (HasCallStack) => Holder -> Text -> [(Text, Text)] -> IO Exchange
submit holder action fields = submitBody holder action (renderSimpleQuery False (map (bimap encodeUtf8 encodeUtf8) fields))

submitBody :: (HasCallStack) => Holder -> Text -> ByteString -> IO Exchange
submitBody holder action body = formTo holder ("/" <> action) body >>= respondAt holder

-- | A mistake in an address would otherwise look like a denied link.
respondAt :: (HasCallStack) => Holder -> Request -> IO Exchange
respondAt holder request = do
    assertBool "nothing has this address" (isJust (route (requestMethod request) (pathInfo request)))
    respond holder request

-- | A request with this body, for tests that change it.
formTo :: Holder -> Text -> ByteString -> IO Request
formTo holder rest body = (\form -> form{pathInfo = pathInfo address, queryString = queryString address}) <$> formRequest body
  where
    address = requestTo holder rest

-- | A GET request for a page, for tests that change it.
requestTo :: Holder -> Text -> Request
requestTo holder rest = defaultRequest{pathInfo = segments, queryString = query}
  where
    (segments, query) = decodePath (encodeUtf8 ("/b/" <> bearerOf holder <> rest))

respond :: Holder -> Request -> IO Exchange
respond = runApplication . serverOf

pageOf :: Exchange -> [Node]
pageOf = parsePage . exchangeBody

------------------------------------------------------------------------
-- Assertions
------------------------------------------------------------------------

assertStatus :: (HasCallStack) => Int -> Exchange -> Assertion
assertStatus status response = exchangeStatus response @?= status

-- | The response leads to this address on the same server.
assertRedirect :: (HasCallStack) => Text -> Exchange -> Assertion
assertRedirect address response = (exchangeStatus response, lookup "Location" (exchangeHeaders response), exchangeBody response) @?= (303, Just (encodeUtf8 address), "")

-- | The response is the same as the one to a link that never existed.
assertDenied :: (HasCallStack) => Exchange -> Assertion
assertDenied response = do
    reference <- runApplication (application ignoreMessages (error "a malformed link belongs to no collection")) defaultRequest{pathInfo = ["b", "v2.malformed"]}
    assertSameResponse reference response

assertBusy :: (HasCallStack) => Exchange -> Assertion
assertBusy response = (exchangeStatus response, lookup "Retry-After" (exchangeHeaders response)) @?= (503, Just "1")

contains :: (HasCallStack) => Exchange -> [Text] -> Assertion
contains response = mapM_ (assertContains (exchangeBody response) . encodeUtf8)

lacks :: (HasCallStack) => Exchange -> [Text] -> Assertion
lacks response = mapM_ (assertMissing (exchangeBody response) . encodeUtf8)

-- | An action after which the collection of the holder contains the same as before.
unchanged :: (HasCallStack) => Holder -> IO a -> IO a
unchanged holder action = do
    before <- stored
    result <- action
    stored >>= (@?= before)
    pure result
  where
    stored = withDatabase holder $ \connection -> do
        tables <- SQL.query_ connection "SELECT name FROM sqlite_schema WHERE type = 'table'"
        forM tables $ \(Only table) -> (table,) <$> (SQL.query_ connection (statement ("SELECT * FROM " <> table)) :: IO [[Value]])
