{- |
Module      : AdditionTests
Description : Tests of adding an article and of its preview

Most tests start with 'articleFixture' and 'otherArticle', and add an article with 'newUrl'.
-}
module AdditionTests (additionTests) where

import Control.Exception (throwIO, try)
import Control.Monad (forM, forM_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (addUTCTime)
import Database.SQLite.Simple (Connection, Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article (Article (..), ArticleState (..), Title, mkTitle, noTags)
import Eselsohr.Capability
import Eselsohr.Id (ArticleId, parseArticleId)
import Eselsohr.Store (AddResult (..), GrantSummary (..))
import Eselsohr.Store.SQLite.Articles
import Eselsohr.Store.SQLite.Bearer (bearerHash)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Grants (describeGrant)
import Eselsohr.Store.SQLite.Holder (Holder (..))
import Eselsohr.WebUrl (WebUrl, parseWebUrl, renderWebUrl)
import LinkTree
import Numeric.Natural (Natural)
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

additionTests :: TestTree
additionTests = testGroup "Addition" [storedTests, resultTests, quotaTests, limitTests]

------------------------------------------------------------------------
-- Stored articles
------------------------------------------------------------------------

storedTests :: TestTree
storedTests =
    testGroup
        "Stored articles"
        [ testCase "a new article is unread, has no tags, and is at revision zero" . withOwner [] $ \connection owner -> do
            add owner newUrl >>= (@?= Right Accepted)
            storedArticles connection >>= assertSame [StoredArticle (Article newIdentifier newTitle newUrl noTags Unread instant) 0]
        , testCase "the time of its creation has whole microseconds" . withOwner [] $ \connection owner -> do
            add owner{holderClock = pure (addUTCTime 0.0000019 instant)} newUrl >>= (@?= Right Accepted)
            storedArticles connection >>= (@?= [addUTCTime 0.000001 instant]) . map (articleCreatedAt . storedArticle)
        , testCase "the folded title is stored beside the title, and adding the URL again changes neither" . withOwner [] $ \connection owner ->
            forM_ [(newIdentifier, "Über Straßen", Accepted), (otherIdentifier, "Another title", AlreadyStored)] $ \(identifier, title, result) -> do
                addArticle owner quota (pure identifier) newUrl (valid (mkTitle title)) >>= (@?= Right result)
                SQL.query_ connection "SELECT title, title_folded FROM article" >>= (@?= [("Über Straßen" :: Text, "über strassen" :: Text)])
        , testCase "an article with a stored URL stays as it is" . withBoth $ \connection owner -> do
            add owner (articleUrl (storedArticle otherArticle)) >>= (@?= Right AlreadyStored)
            assertUnchanged connection
        , testCase "a URL that is stored while the addition waits counts as stored" . withOwner [] $ \connection owner -> do
            withAnother connection $ \writer -> do
                -- A slow disk doesn’t delay this commit beyond the wait of the addition.
                mapM_ (SQL.execute_ writer) ["PRAGMA synchronous = OFF", "BEGIN IMMEDIATE"]
                insertArticle writer articleFixture
                blockedUntil (commitWhileWaiting writer) (add owner storedUrl) >>= (@?= Right AlreadyStored)
            storedArticles connection >>= assertSame [articleFixture]
        , testCase "an identifier that another article has is a fault" . withBoth $ \connection owner -> do
            addArticle owner quota (pure articleIdentifier) newUrl newTitle >>= (@?= Left StoreFault)
            assertUnchanged connection
        ]

------------------------------------------------------------------------
-- Results
------------------------------------------------------------------------

resultTests :: TestTree
resultTests =
    testGroup
        "Results"
        [ testCase "with ReadArticles, the preview and the addition tell that a URL is stored" $ checkResults AlreadyStored [AddArticles, ReadArticles]
        , testCase "without ReadArticles, a stored URL has the same result as a new one" $ checkResults Accepted [AddArticles]
        , testCase "a stored URL is written to the file like a new one" . withBoth $ \connection _ -> do
            contributor <- linkWith connection [AddArticles] WholeCollection
            withAnother connection $ \observer ->
                forM_ [storedUrl, newUrl] $ \url -> do
                    before <- dataVersion observer
                    add contributor url >>= (@?= Right Accepted)
                    after <- dataVersion observer
                    assertBool ("nothing was written for " <> show (renderWebUrl url)) (after /= before)
        , testCase "a preview looks for the URL only with ReadArticles and only if there is a free place" . withBoth $ \connection owner -> do
            contributor <- linkWith connection (without ReadArticles) WholeCollection
            let statements holder limit = statementsOf connection . previewAddition holder limit

            new <- statements contributor 3 newUrl
            statements contributor 3 storedUrl >>= (@?= new)
            assertBool "the articles were not counted" (any (Text.isInfixOf "count(*)") new)

            forM_ [(2, False), (3, True)] $ \(limit, expected) -> forM_ [newUrl, storedUrl] $ \url -> do
                asked <- any (Text.isInfixOf (renderWebUrl url)) <$> statements owner limit url
                (limit, asked) @?= (limit, expected)
        , testCase "a preview writes nothing" . withBoth $ \connection owner ->
            withAnother connection $ \observer -> do
                before <- dataVersion observer
                forM_ [(limit, url) | limit <- [2, 3], url <- [newUrl, storedUrl]] $ \(limit, url) ->
                    previewAddition owner limit url >>= requireRight
                dataVersion observer >>= (@?= before)
        , testCase "a preview doesn’t wait for another connection that writes" . withBoth $ \connection owner ->
            withAnother connection $ \writer -> do
                SQL.execute_ writer "BEGIN IMMEDIATE"
                previewAddition owner 3 newUrl >>= (@?= Right Accepted)
                SQL.execute_ writer "ROLLBACK"
        , testCase "a link that may not add is denied before the articles are counted" . withBoth $ \connection _ -> do
            SQL.execute_ connection "ALTER TABLE article RENAME TO hidden"
            forM_ [([AddArticles], WholeCollection, StoreFault), (without AddArticles, WholeCollection, StoreDenied), ([minBound .. maxBound], OneArticle articleIdentifier, StoreDenied)] $ \(permissions, scope, failure) -> do
                holder <- linkWith connection permissions scope
                results <- sequence [previewAddition holder 2 newUrl, add holder newUrl]
                (permissions, results) @?= (permissions, [Left failure, Left failure])
        ]
  where
    checkResults known required = withBoth $ \connection _ -> forM_ ([] : others : map pure others) $ \more -> do
        SQL.execute connection "DELETE FROM article WHERE url = ?" (Only (renderWebUrl newUrl))
        holder <- linkWith connection (required <> more) WholeCollection
        results <- forM (zip newIdentifiers [(2, newUrl), (2, storedUrl), (3, storedUrl), (3, newUrl), (4, newUrl)]) $ \(identifier, (limit, url)) ->
            (,) <$> previewAddition holder limit url <*> addArticle holder limit (pure identifier) url newTitle
        (more, results) @?= (more, [(Right result, Right result) | result <- [CollectionFull, CollectionFull, known, Accepted, known]])
        storedArticles connection >>= (@?= [articleIdentifier, otherIdentifier, newIdentifiers !! 3]) . map (articleId . storedArticle)
    others = filter (`notElem` [AddArticles, ReadArticles]) [minBound .. maxBound]

------------------------------------------------------------------------
-- Quota
------------------------------------------------------------------------

quotaTests :: TestTree
quotaTests =
    testGroup
        "Quota of the collection"
        [ testCase "a collection accepts additions until it stores as many articles as the quota" $
            forM_ [(1, CollectionFull), (2, CollectionFull), (3, Accepted), (2 ^ (64 :: Int), Accepted)] $ \(limit, expected) -> withBoth $ \connection owner -> do
                result <- addArticle owner limit (pure newIdentifier) newUrl newTitle
                count <- length <$> storedArticles connection
                (limit, result, count) @?= (limit, Right expected, if expected == Accepted then 3 else 2)
        , testCase "a full collection treats a new and a stored URL alike and writes neither" $
            forM_ [[AddArticles], [AddArticles, ReadArticles], [minBound .. maxBound]] $ \permissions -> withBoth $ \connection _ -> do
                holder <- linkWith connection permissions WholeCollection
                withAnother connection $ \observer -> do
                    before <- dataVersion observer
                    forM_ [newUrl, storedUrl] $ \url -> do
                        result <- addArticle holder 2 (assertFailure "an identifier was generated") url newTitle
                        (permissions, result) @?= (permissions, Right CollectionFull)
                    dataVersion observer >>= (@?= before)
        , testCase "a deletion makes room for one article" . withBoth $ \_ owner -> do
            deleteArticle owner articleIdentifier >>= (@?= Right ())
            addArticle owner 2 (pure newIdentifier) newUrl newTitle >>= (@?= Right Accepted)
            addArticle owner 2 (pure articleIdentifier) storedUrl newTitle >>= (@?= Right CollectionFull)
        , testCase "only one of two connections gets the last free place" . withBoth $ \connection owner ->
            competing connection owner 3 >>= (@?= (Right Accepted, Right CollectionFull))
        ]

------------------------------------------------------------------------
-- Limited additions
------------------------------------------------------------------------

limitTests :: TestTree
limitTests =
    testGroup
        "Links with limited additions"
        [ testCase "without ReadArticles, every accepted addition counts, also with a stored URL" $
            forM_ [[AddArticles], without ReadArticles] $ \permissions ->
                checkAdditions permissions 3 [(newUrl, Accepted, 2), (newUrl, Accepted, 1), (storedUrl, Accepted, 0), (lastUrl, LinkUsedUp, 0), (storedUrl, LinkUsedUp, 0)]
        , testCase "with ReadArticles, a stored URL doesn’t count until the link is used up" $
            forM_ [[AddArticles, ReadArticles], [minBound .. maxBound]] $ \permissions ->
                checkAdditions permissions 2 [(storedUrl, AlreadyStored, 2), (newUrl, Accepted, 1), (newUrl, AlreadyStored, 1), (lastUrl, Accepted, 0), (missingUrl, LinkUsedUp, 0), (storedUrl, LinkUsedUp, 0)]
        , testCase "an addition changes no other field and no other link" . withTree $ \connection -> do
            holder <- linkWith connection [AddArticles] WholeCollection
            SQL.execute_ connection "UPDATE capability SET additions_left = 2 WHERE depth = 1"
            before <- storedGrants connection

            add holder newUrl >>= (@?= Right Accepted)
            storedGrants connection >>= assertSame [if isNumber 9 stored then stored{storedGrant = (storedGrant stored){grantAdditionsLeft = Just 1}} else stored | stored <- before]
        , testCase "without ReadArticles, a new and a stored URL run the same statements" . withBoth $ \connection _ -> do
            holder <- limitedTo connection 2 =<< linkWith connection (without ReadArticles) WholeCollection
            [stored, new] <- forM [storedUrl, newUrl] $ \url ->
                map (Text.replace (renderWebUrl url) "URL") <$> statementsOf connection (add holder url)
            new @?= stored
            additionsLeft holder >>= (@?= Just 0)
        , testCase "a used-up link is refused before the articles are counted" . withBoth $ \connection _ -> do
            holder <- limitedTo connection 0 =<< linkWith connection [minBound .. maxBound] WholeCollection
            additionsLeft holder >>= (@?= Just 0)

            SQL.execute_ connection "ALTER TABLE article RENAME TO hidden"
            previewAddition holder 2 newUrl >>= (@?= Right LinkUsedUp)
            addArticle holder 2 (assertFailure "an identifier was generated") newUrl newTitle >>= (@?= Right LinkUsedUp)
        , testCase "an addition that stores nothing doesn’t count" . withBoth $ \connection _ -> do
            holder <- limitedTo connection 1 =<< linkWith connection [AddArticles] WholeCollection
            let attempt limit generate = addArticle holder limit generate newUrl newTitle

            attempt 2 (pure newIdentifier) >>= (@?= Right CollectionFull)
            attempt quota (pure articleIdentifier) >>= (@?= Left StoreFault)
            try (attempt quota (throwIO CallbackFailure)) >>= (@?= Left CallbackFailure)
            withAnother connection $ \reader -> do
                SQL.execute_ reader "BEGIN DEFERRED"
                storedArticles reader >>= assertSame bothArticles
                await (attempt quota (pure newIdentifier)) >>= (@?= Left StoreBusy)
                SQL.execute_ reader "ROLLBACK"
            assertUnchanged connection
            additionsLeft holder >>= (@?= Just 1)
        , testCase "an addition that can’t be counted is corruption and stores nothing" . withBoth $ \connection _ -> do
            holder <- limitedTo connection 1 =<< linkWith connection [AddArticles] WholeCollection
            -- A damaged index has the same effect as this trigger: the statement changes no row and doesn’t fail.
            SQL.execute_ connection "CREATE TRIGGER uncounted BEFORE UPDATE OF additions_left ON capability BEGIN SELECT RAISE(IGNORE); END"
            add holder newUrl >>= (@?= Left StoreCorrupt)
            assertUnchanged connection
        , testCase "a deleted article gives no addition back" . withBoth $ \connection owner -> do
            holder <- limitedTo connection 1 =<< linkWith connection [AddArticles] WholeCollection
            add holder newUrl >>= (@?= Right Accepted)
            deleteArticle owner newIdentifier >>= (@?= Right ())
            add holder newUrl >>= (@?= Right LinkUsedUp)
        , testCase "only one of two connections gets the last addition" $
            forM_ [[AddArticles], [minBound .. maxBound]] $ \permissions -> withBoth $ \connection _ -> do
                holder <- limitedTo connection 1 =<< linkWith connection permissions WholeCollection
                competing connection holder quota >>= (@?= (Right Accepted, Right LinkUsedUp))
                additionsLeft holder >>= (@?= Just 0)
        ]
  where
    -- Each addition comes after its preview, which has to return the same and to leave the number as it is.
    checkAdditions permissions limit additions = withBoth $ \connection _ -> do
        holder <- limitedTo connection limit =<< linkWith connection permissions WholeCollection
        results <- forM (zip newIdentifiers additions) $ \(identifier, (url, _, _)) -> do
            previewed <- previewAddition holder quota url
            before <- additionsLeft holder
            added <- addArticle holder quota (pure identifier) url newTitle
            after <- additionsLeft holder
            pure ((previewed, before), (added, after))
        results @?= [((Right result, Just before), (Right result, Just after)) | (before, (_, result, after)) <- zip (limit : [after | (_, _, after) <- additions]) additions]

------------------------------------------------------------------------
-- Fixtures
------------------------------------------------------------------------

storedUrl, lastUrl, missingUrl :: WebUrl
storedUrl = articleUrl (storedArticle articleFixture)
lastUrl = valid (parseWebUrl "https://example.com/last")
missingUrl = valid (parseWebUrl "https://example.com/missing")

newIdentifiers :: [ArticleId]
newIdentifiers = [valid (parseArticleId ("123e4567-e89b-42d3-a456-42661417403" <> Text.show number)) | number <- [0 .. 9 :: Int]]

newTitle :: Title
newTitle = valid (mkTitle "A new article")

quota :: Natural
quota = 5000

add :: Holder -> WebUrl -> IO (Either StoreError AddResult)
add holder url = addArticle holder quota (pure newIdentifier) url newTitle

limitedTo :: Connection -> Natural -> Holder -> IO Holder
limitedTo connection count holder = holder <$ SQL.execute connection "UPDATE capability SET additions_left = ? WHERE token_hash = ?" (toInteger count, bearerHash (holderBearer holder))

additionsLeft :: Holder -> IO (Maybe Natural)
additionsLeft holder = summaryAdditionsLeft <$> (describeGrant holder >>= requireRight >>= requireUsable)

------------------------------------------------------------------------
-- Observations
------------------------------------------------------------------------

assertUnchanged :: Connection -> Assertion
assertUnchanged connection = do
    storedArticles connection >>= assertSame bothArticles
    assertAutocommit connection

-- | The statements that a successful operation runs, with their parameters.
statementsOf :: (Show e) => Connection -> IO (Either e a) -> IO [Text]
statementsOf connection operation = do
    recorded <- newIORef []
    SQL.setTrace connection (Just (\statement -> modifyIORef' recorded (statement :)))
    _ <- operation >>= requireRight
    SQL.setTrace connection Nothing
    reverse <$> readIORef recorded

-- | Hold an addition inside its transaction until one with another URL waits for it on a second connection, and return both results.
competing :: Connection -> Holder -> Natural -> IO (Either StoreError AddResult, Either StoreError AddResult)
competing connection holder limit = withAnother connection $ \other -> do
    results <-
        interleaved
            (\hold -> addArticle holder limit (newIdentifier <$ hold) newUrl newTitle)
            (addArticle (through other holder) limit (assertFailure "an identifier was generated") lastUrl newTitle)
    storedArticles other >>= (@?= [articleIdentifier, otherIdentifier, newIdentifier]) . map (articleId . storedArticle)
    pure results
