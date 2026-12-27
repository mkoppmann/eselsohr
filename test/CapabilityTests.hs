{- |
Module      : CapabilityTests
Description : Validation of the path from a grant to the root

Links are used with 'validateChain' and managed with 'validateGrantStructure', which only differ about expired grants.
So 'accepted' and 'rejected' expect the same from both, and 'onlyManageable' is for links that have expired.
-}
module CapabilityTests (capabilityTests) where

import Control.Monad (forM_)
import Data.Either (isRight)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Time (addUTCTime)
import Eselsohr.Capability
import Eselsohr.Id (CapabilityId)
import GHC.Stack (HasCallStack)
import Grants
import System.Timeout (timeout)
import Test.Tasty (TestTree, localOption, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Test.Tasty.QuickCheck (QuickCheckTests (..), conjoin, forAll, property, testProperty, (===))

capabilityTests :: TestTree
capabilityTests = testGroup "Capability" [pathTests, rootTests, childTests, attenuationTests, generatedTests]

------------------------------------------------------------------------
-- Paths
------------------------------------------------------------------------

pathTests :: TestTree
pathTests =
    testGroup
        "Paths"
        [ testCase "a grant at every depth is valid with all its ancestors" $
            forM_ (NonEmpty.tails1 deepestPath) $ \path -> do
                accepted (toList path)
                map hasValidShape (toList path) @?= (True <$ toList path)
        , testCase "the time of the validation is kept" $
            (chainCheckedAt <$> validateChain now collectionA (grantId root) [root]) @?= Right now
        , testCase "no path, or one of another grant" $ do
            validateChain now collectionA (grantId root) [] @?= Left EmptyChain
            validateChain now collectionA (grantId root) [depth1, root] @?= Left RequestedGrantMismatch
        , testCase "a path that is too long is rejected without a look at its grants" $
            forM_ [[depth4, depth3, depth2, depth1, root, root], repeat root, replicate 6 (error "a grant was evaluated") <> error "the rest was evaluated"] $ \long ->
                timeout 1000000 (rejected ChainTooLong long) >>= (@?= Just ())
        , testCase "every grant belongs to the collection" $
            forM_ [0 .. 4] $ \depth -> forM_ [WholeCollection collectionB, OneArticle collectionB articleA] $ \scope ->
                rejected CollectionMismatch (changed depth (\grant -> grant{grantScope = scope}))
        , testCase "a repeated identifier, also of a grant with other contents" $ do
            rejected RepeatedGrantId [depth4, depth3, depth3, depth1, root]
            rejected RepeatedGrantId [depth4, depth3, depth2{grantId = grantId depth3}, depth1, root]
        , testCase "a missing, misplaced, or additional ancestor" $ do
            forM_ [1 .. 3] $ \depth ->
                rejected (InvalidEdge ParentMismatch) (filter ((/= depth) . grantDepth) (toList deepestPath))
            rejected MissingRoot [depth4, depth3, depth2, depth1]
            rejected (InvalidEdge ParentMismatch) [depth4, depth3, depth1, depth2, root]
            rejected (InvalidEdge InvalidChild) [root{grantId = grantId depth1}, root]
        , testCase "a cycle" $ do
            rejected MissingRoot [depth4{grantParentId = Just (grantId depth4)}]
            rejected MissingRoot [depth4, depth3{grantParentId = Just (grantId depth4)}]
            rejected (InvalidEdge ParentMismatch) [depth4, depth3, depth2, depth1{grantParentId = Just (grantId depth4)}, root]
        ]

------------------------------------------------------------------------
-- Single grants
------------------------------------------------------------------------

rootTests :: TestTree
rootTests =
    testCase "a root has every permission on the whole collection, depth zero, and no limits" $
        forM_ (narrowed <> [root{grantPermissions = Set.delete permission everyPermission} | permission <- [minBound ..]]) $ \invalid -> do
            rejected InvalidRoot [invalid]
            hasValidShape invalid @?= False
  where
    narrowed =
        [ root{grantScope = OneArticle collectionA articleA}
        , root{grantExpiresAt = Just (at 100)}
        , root{grantDepth = 1}
        , root{grantDepth = -1}
        , root{grantOneTime = Just Unopened}
        , root{grantOneTime = Just Opened}
        , root{grantAdditionsLeft = Just 1}
        ]

childTests :: TestTree
childTests =
    testCase "every other grant has a parent, a deadline, a depth from one to four, and at most 1,000 additions, which need AddArticles" $ do
        forM_ [1 .. 4] $ \depth -> forM_ malformed $ \change -> do
            rejected (InvalidEdge InvalidChild) (changed depth change)
            all hasValidShape (changed depth change) @?= False
        forM_ [0, 1, 1000] $ \left ->
            accepted [depth4{grantAdditionsLeft = Just left}, depth3, depth2, depth1, root]
  where
    malformed =
        [ \grant -> grant{grantParentId = Nothing}
        , \grant -> grant{grantParentId = Just (grantId grant)}
        , \grant -> grant{grantExpiresAt = Nothing}
        , \grant -> grant{grantDepth = -1}
        , \grant -> grant{grantDepth = 0}
        , \grant -> grant{grantDepth = 5}
        , \grant -> grant{grantAdditionsLeft = Just 1001}
        , \grant -> grant{grantAdditionsLeft = Just 0, grantPermissions = Set.delete AddArticles everyPermission}
        ]

------------------------------------------------------------------------
-- Parents and children
------------------------------------------------------------------------

attenuationTests :: TestTree
attenuationTests =
    testGroup
        "Attenuation"
        [ testCase "a child is exactly one level deeper than its parent" $
            forM_ (NonEmpty.init (NonEmpty.tails1 deepestPath)) $ \(child :| above) -> forM_ (filter (/= grantDepth child) [1 .. 4]) $ \depth ->
                rejected (InvalidEdge DepthMismatch) (child{grantDepth = depth} : above)
        , testCase "only a grant with Delegate has children" $ do
            accepted [depth4{grantPermissions = Set.empty}, depth3, depth2, depth1, root]
            forM_ [1 .. 3] $ \depth ->
                rejected (InvalidEdge DelegateRequired) (changed depth (without Delegate))
        , testCase "a child has no permission that its parent lacks" $
            forM_ [1 .. 3] $ \depth -> forM_ (filter (/= Delegate) [minBound ..]) $ \permission ->
                rejected (InvalidEdge PermissionsIncreased) (changed depth (without permission))
        , testCase "a scope can be narrowed but not widened or changed" $ do
            accepted [depth4{grantScope = onlyA}, depth3{grantScope = onlyA}, depth2, depth1, root]
            rejected (InvalidEdge ScopeWidened) [depth4, depth3{grantScope = onlyA}, depth2, depth1, root]
            rejected (InvalidEdge ScopeWidened) [depth4{grantScope = OneArticle collectionA articleB}, depth3{grantScope = onlyA}, depth2, depth1, root]
        , testCase "a child doesn’t outlive its parent" $ do
            accepted [depth4{grantExpiresAt = grantExpiresAt depth3}, depth3, depth2, depth1, root]
            rejected (InvalidEdge ChildOutlivesParent) [depth4{grantExpiresAt = addUTCTime picosecond <$> grantExpiresAt depth3}, depth3, depth2, depth1, root]
        , testCase "an unopened grant has no children" $ do
            forM_ [1 .. 4] $ \depth ->
                accepted (changed depth (\grant -> grant{grantOneTime = Just Opened}))
            accepted [depth4{grantOneTime = Just Unopened}, depth3, depth2, depth1, root]
            forM_ [1 .. 3] $ \depth ->
                rejected (InvalidEdge ParentUnopened) (changed depth (\grant -> grant{grantOneTime = Just Unopened}))
        , testCase "nothing below a grant with limited additions has AddArticles" $ do
            let limited = depth2{grantAdditionsLeft = Just 3}
            accepted [without AddArticles depth4, without AddArticles depth3, limited, depth1, root]
            rejected (InvalidEdge PermissionsIncreased) [depth4, without AddArticles depth3, limited, depth1, root]
            forM_ [Nothing, Just 0, Just 3] $ \left ->
                rejected (InvalidEdge PermissionsIncreased) [depth3{grantAdditionsLeft = left}, limited, depth1, root]
        , testCase "a grant has expired at its deadline, and with it every grant below" $ do
            forM_ [1 .. 4] $ \depth -> forM_ [now, addUTCTime (-picosecond) now] $ \deadline ->
                onlyManageable (endingFrom depth deadline)
            accepted (endingFrom 1 (addUTCTime picosecond now))
        ]
  where
    without permission grant = grant{grantPermissions = Set.delete permission (grantPermissions grant)}
    onlyA = OneArticle collectionA articleA
    endingFrom depth deadline = [if grantDepth grant >= depth then grant{grantExpiresAt = Just deadline} else grant | grant <- toList deepestPath]

------------------------------------------------------------------------
-- Generated trees
------------------------------------------------------------------------

generatedTests :: TestTree
generatedTests =
    localOption (QuickCheckTests 500) . testProperty "every path of a generated tree is valid until its first grant expires, and can still be managed then" . forAll genTree $ \(instant, tree) ->
        conjoin
            [ conjoin
                [ (chainGrants <$> validateAt instant) === Right path
                , maybe (property True) (\deadline -> map (isRight . validateAt) [addUTCTime (-picosecond) deadline, deadline] === [True, False]) (grantExpiresAt grant)
                , validateGrantStructure collectionA (grantId grant) (toList path) === Right path
                ]
            | path@(grant :| _) <- treePaths tree
            , let validateAt time = validateChain time collectionA (grantId grant) (toList path)
            ]

------------------------------------------------------------------------
-- Assertions
------------------------------------------------------------------------

-- | The path to 'depth4' after a change of the grant at this depth.
changed :: Int -> (GrantSnapshot -> GrantSnapshot) -> [GrantSnapshot]
changed depth change = [if grantDepth grant == depth then change grant else grant | grant <- toList deepestPath]

accepted :: (HasCallStack) => [GrantSnapshot] -> Assertion
accepted path = do
    (toList . chainGrants <$> used path) @?= Right path
    (toList <$> managed path) @?= Right path

rejected :: (HasCallStack) => ChainError -> [GrantSnapshot] -> Assertion
rejected problem path = do
    used path @?= Left problem
    managed path @?= Left problem

onlyManageable :: (HasCallStack) => [GrantSnapshot] -> Assertion
onlyManageable path = do
    used path @?= Left (InvalidEdge ChildExpired)
    (toList <$> managed path) @?= Right path

used :: [GrantSnapshot] -> Either ChainError ValidChain
used path = validateChain now collectionA (requested path) path

managed :: [GrantSnapshot] -> Either ChainError (NonEmpty GrantSnapshot)
managed path = validateGrantStructure collectionA (requested path) path

requested :: [GrantSnapshot] -> CapabilityId
requested = maybe (error "a path without grants") grantId . listToMaybe
