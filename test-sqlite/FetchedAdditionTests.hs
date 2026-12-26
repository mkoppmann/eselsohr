{- |
Module      : FetchedAdditionTests
Description : Tests of additions with a fetched title

The tests use a t'PublicWeb' that records every requested URL and answers in place of a website.
It can also act before it answers, for example revoke the link of the holder through another connection.
Such an event has to commit at once, which it can’t while the addition has a transaction open.
-}
module FetchedAdditionTests (fetchedAdditionTests) where

import Bluefin.IO (IOE, effIO, runEff)
import Control.Concurrent (forkFinally, killThread, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (AsyncException (..), bracket, fromException, throwIO, try)
import Control.Monad (forM_, (>=>))
import Data.ByteString qualified as ByteString
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Tree (Tree (..))
import Database.SQLite.Simple (Connection, Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article (Article (..), Title, mkTitle, renderTitle, urlTitle)
import Eselsohr.Capability
import Eselsohr.Fetch (PublicWeb (..))
import Eselsohr.Fetch.Addition (addWithFetchedTitle)
import Eselsohr.Id (ArticleId, parseArticleId)
import Eselsohr.Store (AddResult (..), Failure (..), StoreFault (..))
import Eselsohr.Store.Runtime (Presented (..), present, withHost)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.SQLite.Articles (addArticle)
import Eselsohr.Store.SQLite.Bearer (Bearer, newBearer, renderBearer)
import Eselsohr.Store.SQLite.Codec (StoredArticle (..))
import Eselsohr.Store.SQLite.Delete (deleteCollection)
import Eselsohr.Store.SQLite.Descendants (revokeLink)
import Eselsohr.Store.SQLite.Open (mkCollectionDirectory)
import Eselsohr.WebUrl (WebUrl, parseWebUrl, renderWebUrl)
import LinkTree
import SqliteFixtures
import System.FilePath (takeDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

fetchedAdditionTests :: TestTree
fetchedAdditionTests = testGroup "Addition with a fetched title" [requestTests, eventTests, failureTests]

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

requestTests :: TestTree
requestTests =
    testGroup
        "Requests"
        [ testCase "an article whose page has no title gets its URL as one" . withHolder [AddArticles] whole $ \connection host -> do
            forM_ [storedUrl, freshUrl] $ \url -> add host holder (pure Nothing) url >>= (@?= (Right Accepted, [renderWebUrl url]))
            assertArticles connection [(freshUrl, urlTitle freshUrl)]
        , testCase "a link that may not add causes no request" $
            forM_ (([minBound .. maxBound], OneArticle collection articleIdentifier) : [(permissions, whole) | permissions <- everythingElse : [] : map pure everythingElse]) $ \(permissions, scope) ->
                withHolder permissions scope $ \_ host -> do
                    outcome <- add host holder titled freshUrl
                    (permissions, outcome) @?= (permissions, (Left Denied, []))
        , testCase "an expired, a revoked, and an unknown link cause no request" . withHolder [AddArticles] whole $ \connection host -> do
            elsewhere <- requireRight (newBearer otherCollection (ByteString.replicate 32 3))
            revoke 3 connection
            forM_ [(host{hostClock = pure (later 90)}, bearerOf 2), (host, holder), (host, bearerOf 8), (host, elsewhere)] $ \(asked, bearer) ->
                add asked bearer titled freshUrl >>= (@?= (Left Denied, []))
            add host (bearerOf 2) titled freshUrl >>= (@?= (Right Accepted, [renderWebUrl freshUrl]))
        , testCase "a full collection causes no request" $
            forM_ [[AddArticles], [minBound .. maxBound]] $ \permissions -> withHolder permissions whole $ \_ host ->
                forM_ [freshUrl, storedUrl] $ add host{hostQuota = 2} holder titled >=> (@?= (Right CollectionFull, []))
        , testCase "a used-up link causes no request, but its last addition does" $
            forM_ [[AddArticles], [minBound .. maxBound]] $ \permissions -> withHolder permissions whole $ \connection host -> do
                limitTo 1 connection
                add host holder titled freshUrl >>= (@?= (Right Accepted, [renderWebUrl freshUrl]))
                forM_ [freshUrl, storedUrl, otherUrl] $ add host{hostQuota = 4} holder titled >=> (@?= (Right LinkUsedUp, []))
        , testCase "a busy and a corrupt collection cause no request" . withHolder [AddArticles] whole $ \connection host -> do
            SQL.execute_ connection "BEGIN EXCLUSIVE"
            forM_ [holder, bearerOf 8] $ \bearer -> add host bearer titled freshUrl >>= (@?= (Left (Fault Busy), []))
            SQL.execute_ connection "ROLLBACK"
            SQL.execute_ connection "PRAGMA ignore_check_constraints = ON"
            SQL.execute_ connection "UPDATE capability SET depth = 99 WHERE depth = 2"
            add host holder titled freshUrl >>= (@?= (Left (Fault Corrupt), []))
        , testCase "a holder with ReadArticles learns about a stored URL without a request" $
            forM_ [[AddArticles, ReadArticles], [minBound .. maxBound]] $ \permissions -> withHolder permissions whole $ \connection host -> do
                add host holder titled storedUrl >>= (@?= (Right AlreadyStored, []))
                assertArticles connection []
        , testCase "for any other holder, a stored URL is requested like a new one and stays as it is" $
            forM_ [[AddArticles], filter (/= ReadArticles) [minBound .. maxBound]] $ \permissions -> withHolder permissions whole $ \connection host -> do
                forM_ [storedUrl, freshUrl] $ \url -> add host holder titled url >>= (@?= (Right Accepted, [renderWebUrl url]))
                assertArticles connection [(freshUrl, fetchedTitle)]
        ]
  where
    everythingElse = filter (/= AddArticles) [minBound .. maxBound]

------------------------------------------------------------------------
-- Events during the request
------------------------------------------------------------------------

eventTests :: TestTree
eventTests =
    testGroup
        "Events during the request"
        [ event "nothing happens" (\_ _ -> pure ()) (Right Accepted) added
        , event "another connection locks the collection" (\connection _ -> SQL.execute_ connection "BEGIN EXCLUSIVE" >> SQL.execute_ connection "ROLLBACK") (Right Accepted) added
        , event "the link is revoked" (\connection _ -> revoke 3 connection) (Left Denied) (const [])
        , event "the link above it is revoked" (\connection _ -> revoke 2 connection) (Left Denied) (const [])
        , event "the link expires" (\_ expire -> expire) (Left Denied) (const [])
        , event "the last free place is taken" (\connection _ -> addByOwner connection otherUrl) (Right CollectionFull) (const [(otherUrl, ownTitle)])
        , testCase "the last addition is used" . withHolder [AddArticles] whole $ \connection host -> do
            limitTo 1 connection
            let race = addArticle connection holder (pure instant) 4 (pure otherNewIdentifier) otherUrl ownTitle >>= (@?= Right Accepted)
            add host{hostQuota = 4} holder (race >> titled) freshUrl >>= (@?= (Right LinkUsedUp, [renderWebUrl freshUrl]))
            assertArticles connection [(otherUrl, ownTitle)]
        , testCase "the collection is deleted" . withHolder [AddArticles] whole $ \connection host -> do
            add host holder (deleteCollection connection (bearerOf 1) (pure instant) >>= (@?= Right ()) >> titled) freshUrl >>= (@?= (Left Denied, [renderWebUrl freshUrl]))
            storedArticles connection >>= assertSame []
        , testCase "the URL is stored" $
            forM_ [(AlreadyStored, [AddArticles, ReadArticles]), (Accepted, [AddArticles])] $ \(expected, permissions) -> withHolder permissions whole $ \connection host -> do
                add host{hostQuota = 4} holder (addByOwner connection freshUrl >> titled) freshUrl >>= (@?= (Right expected, [renderWebUrl freshUrl]))
                assertArticles connection [(freshUrl, ownTitle)]
        ]
  where
    event name act expected remaining = testCase name . forM_ [(Just fetchedTitle, fetchedTitle), (Nothing, urlTitle freshUrl)] $ \(answer, title) -> withHolder [AddArticles] whole $ \connection host -> do
        now <- newIORef instant
        add host{hostClock = readIORef now} holder (answer <$ act connection (writeIORef now (later 60))) freshUrl >>= (@?= (expected, [renderWebUrl freshUrl]))
        assertArticles connection (remaining title)
    added title = [(freshUrl, title)]
    addByOwner connection url = addArticle connection (bearerOf 1) (pure instant) 4 (pure otherNewIdentifier) url ownTitle >>= (@?= Right Accepted)

------------------------------------------------------------------------
-- Failures during the request
------------------------------------------------------------------------

failureTests :: TestTree
failureTests =
    testGroup
        "Failures during the request"
        [ testCase "an exception propagates and adds nothing" . withHolder [AddArticles] whole $ \connection host -> do
            try (add host holder (throwIO CallbackFailure) freshUrl) >>= (@?= Left CallbackFailure)
            assertArticles connection []
        , testCase "a cancellation propagates and adds nothing" . withHolder [AddArticles] whole $ \connection host -> do
            entered <- newEmptyMVar
            blocked <- newEmptyMVar @()
            finished <- newEmptyMVar
            bracket (forkFinally (add host holder (putMVar entered () >> takeMVar blocked >> titled) freshUrl) (putMVar finished)) killThread $ \worker -> do
                await (takeMVar entered)
                killThread worker
                outcome <- await (takeMVar finished)
                either ((@?= Just ThreadKilled) . fromException) (const (assertFailure "the addition was not cancelled")) outcome
            assertArticles connection []
        ]

------------------------------------------------------------------------
-- Fixtures
------------------------------------------------------------------------

{- | Run with a collection of two articles that has one more place, the link 2 with every permission, and the link 3 below it with these permissions.
Link 2 expires after 90 seconds, and link 3 after 60.
-}
withHolder :: [Permission] -> Scope -> (Connection -> CollectionHost -> IO a) -> IO a
withHolder permissions scope use = withGrants grants $ \path connection -> do
    directory <- requireRight =<< mkCollectionDirectory (osPath (takeDirectory path))
    host <- hostAt instant directory
    use connection host{hostQuota = 3}
  where
    grants = [rootLabel grantTree, grantBelow 1 2 everyPermission whole 90 Nothing, grantBelow 2 3 (Set.fromList permissions) scope 60 Nothing]

holder :: Bearer
holder = bearerOf 3

-- | Add a URL while the website answers with this title, and return the result with all requested URLs.
add :: CollectionHost -> Bearer -> IO (Maybe Title) -> WebUrl -> IO (Either Failure AddResult, [Text])
add host bearer answer url = do
    requests <- newIORef []
    result <- runEff $ \io -> withHost io host $ \collections ->
        case present collections (renderBearer bearer) of
            Nothing -> effIO io (assertFailure "the bearer is malformed")
            Just presented -> addWithFetchedTitle (website io requests) (presentedWriter presented) url
    (result,) <$> readIORef requests
  where
    website :: IOE e -> IORef [Text] -> PublicWeb e
    website io requests = PublicWeb $ \requested -> effIO io (modifyIORef' requests (renderWebUrl requested :) >> answer)

titled :: IO (Maybe Title)
titled = pure (Just fetchedTitle)

-- | The collection contains the two articles of 'withHolder' unchanged, and then these.
assertArticles :: Connection -> [(WebUrl, Title)] -> Assertion
assertArticles connection added = do
    (before, new) <- splitAt 2 <$> storedArticles connection
    assertSame [articleFixture, otherArticle] before
    [(renderWebUrl (articleUrl article), renderTitle (articleTitle article)) | StoredArticle article _ <- new] @?= [(renderWebUrl url, renderTitle title) | (url, title) <- added]

-- | Set how many additions the 'holder' has left.
limitTo :: Int -> Connection -> IO ()
limitTo number connection = SQL.execute connection "UPDATE capability SET additions_left = ? WHERE depth = 2" (Only number)

revoke :: Int -> Connection -> Assertion
revoke number connection = revokeLink connection (bearerOf 1) (pure instant) (identifierOf number) >>= (@?= Right ())

whole :: Scope
whole = WholeCollection collection

storedUrl, freshUrl, otherUrl :: WebUrl
storedUrl = articleUrl (storedArticle articleFixture)
freshUrl = valid (parseWebUrl "https://example.com/fresh")
otherUrl = valid (parseWebUrl "https://example.com/elsewhere")

fetchedTitle, ownTitle :: Title
fetchedTitle = valid (mkTitle "The title of the page")
ownTitle = valid (mkTitle "The title of the owner")

otherNewIdentifier :: ArticleId
otherNewIdentifier = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174099")
