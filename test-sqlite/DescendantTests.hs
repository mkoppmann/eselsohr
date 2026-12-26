{- |
Module      : DescendantTests
Description : Protected listing and revocation tests of the links below a grant

The tests present each bearer of 'grantTree' and compare the listed and the revoked links with the part of the tree below its grant.
A link whose name can’t be read shows whether an operation has loaded it.
-}
module DescendantTests (descendantTests) where

import Control.Concurrent (forkFinally, killThread, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (AsyncException (..), bracket, fromException, throwIO, try)
import Control.Monad (forM_, void)
import Data.Foldable (toList)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List qualified as List
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Tree (Tree (..))
import Database.SQLite.Simple (Connection (..), Only (..))
import Database.SQLite.Simple qualified as SQL
import Database.SQLite.Simple.Function (createFunction)
import Database.SQLite3.Direct qualified as Direct
import Eselsohr.Article (Article (..))
import Eselsohr.Capability
import Eselsohr.Store (IssueResult (..), LinkList (..), LinkTarget (..), ListedLink (..))
import Eselsohr.Store.SQLite.Articles (StoreError (..), runWriteTransaction)
import Eselsohr.Store.SQLite.Bearer (bearerHash)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Descendants
import Eselsohr.Store.SQLite.Links (LinkLimits (..), issueLink)
import LinkTree
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

descendantTests :: TestTree
descendantTests = testGroup "Links below a grant" [listTests, denialTests, corruptionTests, revocationTests, raceTests, rollbackTests]

------------------------------------------------------------------------
-- Lists
------------------------------------------------------------------------

listTests :: TestTree
listTests =
    testGroup
        "Lists"
        [ testCase "the owner sees each link above those issued below it, the newest first" . withTree $ \connection -> do
            let titled = SingleArticle . Just . articleTitle . storedArticle
                expected =
                    [ Node (ListedLink (identifierOf 6) Nothing (Set.fromList [AddArticles, Delegate, InspectLinks]) EveryArticle (later 80) Nothing Nothing) [Node (ListedLink (identifierOf 7) (Just (named "Contributor")) (Set.singleton AddArticles) (titled otherArticle) (later 70) Nothing Nothing) []]
                    , Node
                        (ListedLink (identifierOf 2) (Just (named "Tablet")) everyPermission EveryArticle (later 90) Nothing Nothing)
                        [ Node (ListedLink (identifierOf 5) Nothing everyPermission EveryArticle (later 60) Nothing Nothing) []
                        , Node (ListedLink (identifierOf 3) (Just (named "Tablet")) everyPermission (titled articleFixture) (later (-10)) Nothing Nothing) [Node (ListedLink (identifierOf 4) Nothing (Set.fromList [ReadArticles, Delegate, InspectLinks]) (titled articleFixture) (later (-20)) Nothing Nothing) []]
                        ]
                    ]
            listLinks connection (bearerOf 1) (pure instant) >>= (@?= Right (LinkList instant expected))
        , testCase "a one-time link is listed with its state, but otherwise like a usual one, and can be revoked" $ do
            usual <- withTree (\connection -> listLinks connection (bearerOf 1) (pure instant) >>= requireRight)
            forM_ [(5, Unopened), (5, Opened), (4, Unopened), (2, Opened)] $ \(number, state) -> withGrants (treeWith (Just state) number) $ \_ connection -> do
                let marked entry = if linkId entry == identifierOf number then entry{linkOneTime = Just state} else entry
                listLinks connection (bearerOf 1) (pure instant) >>= (@?= Right usual{listedLinks = map (fmap marked) (listedLinks usual)})
                revokeLink connection (bearerOf 1) (pure instant) (identifierOf number) >>= (@?= Right ())
                storedGrants connection >>= (@?= filter (`notElem` map numberOfStored (toList (subtree number))) [1 .. 7]) . map numberOfStored
        , testCase "a link with limited additions is listed with those that are left" . withTree $ \connection ->
            forM_ [0, 1, 1000] $ \number -> do
                SQL.execute connection "UPDATE capability SET additions_left = ? WHERE token_hash = ?" (number :: Int, bearerHash (bearerOf 5))
                links <- listLinks connection (bearerOf 1) (pure instant) >>= requireRight
                [(linkId entry, linkAdditionsLeft entry) | entry <- concatMap toList (listedLinks links), isJust (linkAdditionsLeft entry)] @?= [(identifierOf 5, Just (fromIntegral number))]
        , testCase "every link sees exactly those below it, and nothing of any other" . withTree $ \connection ->
            forM_ (subtrees grantTree) $ \(Node (StoredGrant presented _ _) below) -> do
                let expired = maybe False (<= instant) (grantExpiresAt presented)
                    listing = not expired && InspectLinks `Set.member` grantPermissions presented
                result <- listLinks connection (bearerOf (numberOf presented)) (pure instant)
                if listing
                    then requireRight result >>= (@?= map (fmap (grantId . storedGrant)) (reverse (map mirrored below))) . map (fmap linkId) . listedLinks
                    else assertLeft StoreDenied result
        , testCase "a title appears only if the presented link may read this article" $
            forM_ [(permissions, scope, state) | permissions <- [everyPermission, Set.delete ReadArticles everyPermission], scope <- [WholeCollection collection, OneArticle collection articleIdentifier], state <- [Nothing, Just Unopened, Just Opened]] $ \(permissions, scope, state) -> withCollection $ \connection -> do
                insertGrant connection collection (grantBelow 1 2 permissions scope 90 Nothing)
                insertGrant connection collection (inState state (grantBelow 2 3 Set.empty (OneArticle collection articleIdentifier) 80 Nothing))
                links <- listLinks connection (bearerOf 2) (pure instant) >>= requireRight
                let title = if ReadArticles `Set.member` permissions then Just (articleTitle (storedArticle articleFixture)) else Nothing
                map (fmap linkTarget) (listedLinks links) @?= [Node (SingleArticle title) []]
        , testCase "a link shows the permissions that it can use" . withCollection $ \connection -> do
            let sets = [Set.fromList [Delegate, permission] | permission <- [minBound .. maxBound]]
            forM_ (zip [2 ..] sets) $ \(number, permissions) -> insertGrant connection collection (grantBelow 1 number permissions (WholeCollection collection) 90 Nothing)
            links <- listLinks connection (bearerOf 1) (pure instant) >>= requireRight
            map (linkPermissions . rootLabel) (listedLinks links) @?= reverse sets
            SQL.execute_ connection "DELETE FROM capability_permission WHERE permission = 'delegate' AND capability_id IN (SELECT id FROM capability WHERE depth = 1)"
            undelegated <- listLinks connection (bearerOf 1) (pure instant) >>= requireRight
            map (linkPermissions . rootLabel) (listedLinks undelegated) @?= reverse [if permission `elem` [Delegate, InspectLinks, RevokeLinks] then Set.empty else Set.singleton permission | permission <- [minBound .. maxBound]]
        , testCase "a collection with 999 links below the owner is listed completely" . withCollection $ \connection -> do
            insertGrant connection collection (grantBelow 1 2 everyPermission (WholeCollection collection) 90 Nothing)
            SQL.withTransaction connection $ do
                SQL.execute connection "WITH RECURSIVE number (n) AS (SELECT 1 UNION ALL SELECT n + 1 FROM number WHERE n < 998) INSERT INTO capability (id, token_hash, parent_id, expires_at, depth) SELECT unhex(printf('123e4567e89b42d3a4574266%08x', n)), randomblob(32), parent.id, parent.expires_at, 2 FROM number, capability AS parent WHERE parent.token_hash = ?" (Only (bearerHash (bearerOf 2)))
                SQL.execute_ connection "INSERT INTO capability_permission SELECT id, permission FROM capability, (SELECT DISTINCT permission FROM capability_permission) WHERE depth = 2"
            links <- listLinks connection (bearerOf 1) (pure instant) >>= requireRight
            map (map length . subForest) (listedLinks links) @?= [replicate 998 1]
            listLinks connection (bearerOf 2) (pure instant) >>= (@?= Right 998) . fmap (length . listedLinks)
        , testCase "a link without links below it gets an empty list" . withTree $ \connection -> do
            insertGrant connection collection (grantBelow 1 8 (Set.fromList [Delegate, InspectLinks]) (WholeCollection collection) 90 Nothing)
            listLinks connection (bearerOf 8) (pure instant) >>= (@?= Right (LinkList instant []))
        , testCase "the list has the one time that was sampled inside its transaction" . withTree $ \connection -> do
            samples <- newIORef []
            let sample = do
                    autocommit <- Direct.getAutoCommit (connectionHandle connection)
                    modifyIORef' samples (autocommit :)
                    pure (later 1)
            listLinks connection (bearerOf 1) sample >>= (@?= Right (later 1)) . fmap listedAt
            readIORef samples >>= (@?= [False])
        ]

------------------------------------------------------------------------
-- Denials
------------------------------------------------------------------------

denialTests :: TestTree
denialTests =
    testGroup
        "Denials"
        [ testCase "a link that can’t inspect links is denied before any link is loaded, and an expired one as well" $
            forM_ [(everyPermission, 90, StoreCorrupt), (Set.delete InspectLinks everyPermission, 90, StoreDenied), (everyPermission, 0, StoreDenied)] $ \(permissions, seconds, failure) -> withCollection $ \connection -> do
                insertGrant connection collection (grantBelow 1 2 permissions (WholeCollection collection) seconds Nothing)
                insertGrant connection collection (grantBelow 2 3 Set.empty (WholeCollection collection) (-10) Nothing)
                SQL.execute_ connection "UPDATE capability SET petname = CAST(X'FF' AS TEXT) WHERE depth = 2"
                listLinks connection (bearerOf 2) (pure instant) >>= assertLeft failure
        , testCase "a link that can’t have links below it is denied" . withCollection $ \connection -> do
            insertGrant connection collection (grantBelow 1 2 (Set.delete Delegate everyPermission) (WholeCollection collection) 90 Nothing)
            listLinks connection (bearerOf 2) (pure instant) >>= assertLeft StoreDenied
        , testCase "an expired or revoked link is denied" . withTree $ \connection -> do
            listLinks connection (bearerOf 2) (pure (later 90)) >>= assertLeft StoreDenied
            SQL.execute connection "DELETE FROM capability WHERE token_hash = ?" (Only (bearerHash (bearerOf 2)))
            listLinks connection (bearerOf 2) (pure instant) >>= assertLeft StoreDenied
            listLinks connection (bearerOf 1) (pure instant) >>= (@?= Right [identifierOf 6]) . fmap (map (linkId . rootLabel) . listedLinks)
        ]

------------------------------------------------------------------------
-- Malformed links
------------------------------------------------------------------------

corruptionTests :: TestTree
corruptionTests =
    testGroup "Malformed links" $
        [ testCase name . withTree $ \connection -> do
            mapM_ (SQL.execute_ connection) damage
            forM_ failing $ \number -> listLinks connection (bearerOf number) (pure instant) >>= assertLeft StoreCorrupt
            listLinks connection (bearerOf 6) (pure instant) >>= (@?= Right 1) . fmap (length . listedLinks)
        | (name, failing, damage) <-
            [ ("a permission that the parent lacks", [1, 2], ["DELETE FROM capability_permission WHERE permission = 'read' AND capability_id IN (SELECT parent_id FROM capability WHERE depth = 3)"])
            , ("a deadline after that of the parent", [1, 2], ["UPDATE capability SET expires_at = expires_at + 100000000 WHERE depth = 3"])
            , ("a wrong depth", [1, 2], ["UPDATE capability SET depth = 4 WHERE depth = 3"])
            , ("a wider scope", [1, 2], ["UPDATE capability SET scope_article_id = NULL WHERE depth = 3"])
            , ("a malformed name", [1, 2], ["UPDATE capability SET petname = ' Tablet' WHERE depth = 2 AND petname = 'Tablet'"])
            , ("an unknown permission", [1, 2], ["PRAGMA ignore_check_constraints = ON", "UPDATE capability_permission SET permission = '' WHERE permission = 'read' AND capability_id IN (SELECT id FROM capability WHERE depth = 3)"])
            , ("an unknown state of a one-time link", [1, 2], ["PRAGMA ignore_check_constraints = ON", "UPDATE capability SET one_time = '' WHERE depth = 3"])
            , ("a link below one that nobody has opened", [1, 2], ["UPDATE capability SET one_time = 'unopened' WHERE depth = 2 AND petname = 'Tablet'"])
            , ("a negative number of additions", [1, 2], ["PRAGMA ignore_check_constraints = ON", "UPDATE capability SET additions_left = -1 WHERE petname = 'Tablet' AND depth = 2"])
            , ("too many additions", [1, 2], ["UPDATE capability SET additions_left = 1001 WHERE petname = 'Tablet' AND depth = 2"])
            , ("a number of additions without AddArticles", [1, 2], ["UPDATE capability SET additions_left = 1 WHERE depth = 3"])
            , ("AddArticles below a link with limited additions", [1, 2], ["UPDATE capability SET additions_left = 1 WHERE petname = 'Tablet' AND depth = 1"])
            , ("a malformed title of its article, but not without ReadArticles", [1], ["UPDATE article SET title = ' ' || title"])
            ]
        ]
            <> [ testCase "a link at a fifth level fails the list" . withTree $ \connection -> do
                    insertGrant connection collection (atDepth 4 (grantBelow 4 8 (Set.fromList [ReadArticles, Delegate]) (OneArticle collection articleIdentifier) (-30) Nothing))
                    listLinks connection (bearerOf 1) (pure instant) >>= (@?= Right 7) . fmap (length . concatMap toList . listedLinks)
                    insertGrant connection collection (atDepth 4 (grantBelow 8 9 Set.empty (OneArticle collection articleIdentifier) (-40) Nothing))
                    forM_ [1, 2] $ \number -> listLinks connection (bearerOf number) (pure instant) >>= assertLeft StoreCorrupt
               ]

------------------------------------------------------------------------
-- Revocations
------------------------------------------------------------------------

revocationTests :: TestTree
revocationTests =
    testGroup
        "Revocations"
        ( [ testCase ("link " <> show actor <> " revokes exactly what is below it, if it may revoke links") . withTree $ \connection -> do
                let presented = storedGrant (rootLabel (subtree actor))
                    mayRevoke = RevokeLinks `Set.member` grantPermissions presented && maybe True (> instant) (grantExpiresAt presented)
                    below = concatMap (map numberOfStored . toList) (subForest (subtree actor))
                forM_ [1 .. 8] $ \target -> do
                    result <- revokeLink connection (bearerOf actor) (pure instant) (identifierOf target)
                    let revoked = if target `elem` below then map numberOfStored (toList (subtree target)) else []
                    (target, result) @?= (target, if mayRevoke && (target `elem` below || target == 8) then Right () else Left StoreDenied)
                    remaining <- storedGrants connection
                    assertSame (filter ((`notElem` (if mayRevoke then revoked else [])) . numberOfStored) (toList grantTree)) remaining

                    SQL.execute_ connection "DELETE FROM capability"
                    insertGrants connection collection (toList grantTree)
          | actor <- [1 .. 7]
          ]
            <> [ testCase "a revocation keeps every article and leaves no permissions behind" . withTree $ \connection -> do
                    revokeLink connection (bearerOf 1) (pure instant) (identifierOf 2) >>= (@?= Right ())
                    SQL.query_ connection "SELECT count(*) FROM article" >>= (@?= [Only (2 :: Int)])
                    SQL.query_ connection "SELECT count(*) FROM capability_permission WHERE capability_id NOT IN (SELECT id FROM capability)" >>= (@?= [Only (0 :: Int)])
               , testCase "a denied revocation reads nothing of its target" . withTree $ \connection -> do
                    SQL.execute_ connection "PRAGMA ignore_check_constraints = ON"
                    SQL.execute_ connection "UPDATE capability SET token_hash = x'00' WHERE petname = 'Contributor'"
                    revokeLink connection (bearerOf 6) (pure instant) (identifierOf 7) >>= (@?= Left StoreDenied)
                    revokeLink connection (bearerOf 2) (pure instant) (identifierOf 7) >>= (@?= Left StoreCorrupt)
               , testCase "a revocation deletes inside its transaction" . withTree $ \connection -> do
                    deletions <- newIORef []
                    let observe = do
                            autocommit <- Direct.getAutoCommit (connectionHandle connection)
                            modifyIORef' deletions (autocommit :)
                            pure (0 :: Int)
                    createFunction connection "observe" observe >>= requireRight
                    SQL.execute_ connection "CREATE TEMP TRIGGER observing BEFORE DELETE ON main.capability BEGIN SELECT observe(); END"
                    revokeLink connection (bearerOf 1) (pure instant) (identifierOf 6) >>= (@?= Right ())
                    readIORef deletions >>= (@?= [False, False])
               , testCase "a link at depth four can be revoked" . withTree $ \connection -> do
                    insertGrant connection collection (atDepth 4 (grantBelow 4 8 Set.empty (OneArticle collection articleIdentifier) (-30) Nothing))
                    revokeLink connection (bearerOf 1) (pure instant) (identifierOf 8) >>= (@?= Right ())
                    storedGrants connection >>= assertSame (toList grantTree)
               , testCase "a link with a malformed path can’t be revoked, but the one above it can"
                    $ forM_
                        [ (4, 3, ["UPDATE capability SET expires_at = expires_at + 100000000 WHERE depth = 3"])
                        , (4, 3, ["UPDATE capability SET depth = 4 WHERE depth = 3"])
                        , (4, 3, ["UPDATE capability SET one_time = 'unopened' WHERE depth = 2 AND petname = 'Tablet'"])
                        , (4, 2, ["UPDATE capability SET parent_id = (SELECT id FROM capability WHERE depth = 3) WHERE depth = 2 AND petname = 'Tablet'"])
                        , (9, 8, []) -- The inserted link is at a fifth level.
                        ]
                    $ \(malformed, above, damage) -> withTree $ \connection -> do
                        forM_ [(4, 8), (8, 9)] $ \(parent, number) ->
                            insertGrant connection collection (atDepth 4 (grantBelow parent number (Set.singleton Delegate) (OneArticle collection articleIdentifier) (-30) Nothing))
                        mapM_ (SQL.execute_ connection) damage
                        stored <- storedGrants connection
                        revokeLink connection (bearerOf 1) (pure instant) (identifierOf malformed) >>= (@?= Left StoreCorrupt)
                        storedGrants connection >>= assertSame stored
                        revokeLink connection (bearerOf 1) (pure instant) (identifierOf above) >>= (@?= Right ())
               , testCase "a checked request keeps its link after another check" . withTree $ \connection -> do
                    result <- runWriteTransaction connection (bearerOf 1) (pure instant) $ do
                        request <- checkRevocation (identifierOf 6)
                        _ <- checkRevocation (identifierOf 2)
                        mapM_ removeLink request
                    result @?= Right ()
                    storedGrants connection >>= (@?= [1 .. 5]) . map numberOfStored
               , testCase "a revocation makes room for another link" . withTree $ \connection -> do
                    let issue = issueLink connection (bearerOf 1) (pure instant) (LinkLimits 7 7) fixedBytes readRequest
                    issue >>= assertSame (Right LinkLimitReached)
                    revokeLink connection (bearerOf 1) (pure instant) (identifierOf 7) >>= (@?= Right ())
                    void (issue >>= requireIssued)
               ]
        )

------------------------------------------------------------------------
-- Other connections
------------------------------------------------------------------------

raceTests :: TestTree
raceTests =
    testGroup
        "Order with revocations"
        [ testCase "operations that wait for a revocation are denied" $
            forM_ (writesOf 5) $ \(name, write) -> withTreeFile $ \path connection -> do
                result <- withFileAt path $ \other ->
                    interleaved (\clock -> revokeLink connection (bearerOf 1) clock (identifierOf 2)) (write other (pure instant))
                (revoked, written) <- requireRight result
                (name, revoked, written) @?= (name, Right (), Left StoreDenied)
                storedGrants connection >>= (@?= [1, 6, 7]) . map numberOfStored
        , testCase "operations that began before a revocation finish, and are denied afterward" $
            forM_ (writesOf 5) $ \(name, write) -> withTreeFile $ \path connection -> do
                result <- withFileAt path $ \other ->
                    interleaved (write other) (revokeLink connection (bearerOf 1) (pure instant) (identifierOf 2))
                (written, revoked) <- requireRight result
                (name, written, revoked) @?= (name, Right (), Right ())
                storedGrants connection >>= (@?= [1, 6, 7]) . map numberOfStored
                write connection (pure instant) >>= (@?= Left StoreDenied)
        , testCase "a list that began before a revocation finishes, and the next one is denied" . withTreeFile $ \path connection -> do
            result <- withFileAt path $ \other ->
                interleaved (listLinks other (bearerOf 2)) (revokeLink connection (bearerOf 1) (pure instant) (identifierOf 2))
            (listing, revoked) <- requireRight result
            (length . listedLinks <$> listing, revoked) @?= (Right 2, Right ())
            listLinks connection (bearerOf 2) (pure instant) >>= assertLeft StoreDenied
        , testCase "a list that waits for a revocation is denied" . withTreeFile $ \path connection -> do
            finished <- newEmptyMVar
            SQL.withConnection path $ \reader -> do
                SQL.execute_ reader "BEGIN DEFERRED"
                storedGrants reader >>= (@?= 7) . length
                -- The commit of the revocation waits for this read and keeps new ones from starting.
                bracket (forkFinally (revokeLink connection (bearerOf 1) (pure instant) (identifierOf 2)) (putMVar finished)) killThread $ \_ -> do
                    result <- withFileAt path $ \other -> do
                        awaitBlocked other
                        blockedUntil (SQL.execute_ reader "ROLLBACK") (listLinks other (bearerOf 2) (pure instant))
                    requireRight result >>= assertLeft StoreDenied
                    await (takeMVar finished) >>= either throwIO (@?= Right ())
        , testCase "a revocation is denied if its own link has expired while it waited" . withTreeFile $ \path connection -> do
            now <- newIORef (later 79)
            insertGrant connection collection (grantBelow 1 8 everyPermission (WholeCollection collection) 80 Nothing)
            insertGrant connection collection (grantBelow 8 9 Set.empty (WholeCollection collection) 80 Nothing)
            SQL.withConnection path $ \writer -> do
                SQL.execute_ writer "BEGIN IMMEDIATE"
                let release = writeIORef now (later 80) >> SQL.execute_ writer "ROLLBACK"
                blockedUntil release (revokeLink connection (bearerOf 8) (readIORef now) (identifierOf 9)) >>= (@?= Left StoreDenied)
        ]

------------------------------------------------------------------------
-- Rollback
------------------------------------------------------------------------

rollbackTests :: TestTree
rollbackTests =
    testGroup
        "Rollback of a revocation"
        [ testCase "an exception after the deletion keeps every link" . withTree $ \connection -> do
            clock <- failingOnSecondUse instant (throwIO CallbackFailure)
            result <- try @CallbackFailure (revokeAndCheck connection clock)
            result @?= Left CallbackFailure
            assertComplete connection
        , testCase "cancellation after the deletion keeps every link" . withTree $ \connection -> do
            entered <- newEmptyMVar
            blocked <- newEmptyMVar
            finished <- newEmptyMVar
            clock <- failingOnSecondUse instant (putMVar entered () >> takeMVar blocked)
            bracket (forkFinally (revokeAndCheck connection clock) (putMVar finished)) killThread $ \worker -> do
                await (takeMVar entered)
                killThread worker
                outcome <- await (takeMVar finished)
                either ((@?= Just ThreadKilled) . fromException) (const (assertFailure "the revocation was not cancelled")) outcome
            assertComplete connection
        , testCase "a commit that a lasting read blocks keeps every link" . withTreeFile $ \path connection -> do
            SQL.withConnection path $ \reader -> do
                SQL.execute_ reader "BEGIN DEFERRED"
                storedGrants reader >>= (@?= 7) . length
                await (revokeLink connection (bearerOf 1) (pure instant) (identifierOf 2)) >>= (@?= Left StoreBusy)
                SQL.execute_ reader "ROLLBACK"
            assertComplete connection
        ]
  where
    -- The second check uses the clock again.
    revokeAndCheck connection clock = runWriteTransaction connection (bearerOf 1) clock $ do
        checkRevocation (identifierOf 2) >>= mapM_ removeLink
        void (checkRevocation (identifierOf 6))
    assertComplete connection = do
        storedGrants connection >>= assertSame (toList grantTree)
        assertAutocommit connection

------------------------------------------------------------------------
-- Fixtures
------------------------------------------------------------------------

withCollection :: (Connection -> IO a) -> IO a
withCollection = withGrants [rootLabel grantTree] . const

numberOf :: GrantSnapshot -> Int
numberOf grant = fromMaybe (error "unknown grant") (lookup (grantId grant) [(identifierOf number, number) | number <- [1 .. 9]])

numberOfStored :: StoredGrant -> Int
numberOfStored = numberOf . storedGrant

subtree :: Int -> Tree StoredGrant
subtree number = fromMaybe (error "unknown grant") (List.find ((== number) . numberOfStored . rootLabel) (subtrees grantTree))

subtrees :: Tree a -> [Tree a]
subtrees tree = tree : concatMap subtrees (subForest tree)

mirrored :: Tree a -> Tree a
mirrored (Node value children) = Node value (reverse (map mirrored children))
