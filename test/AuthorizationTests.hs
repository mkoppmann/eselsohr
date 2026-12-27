{- |
Module      : AuthorizationTests
Description : Decisions about operations, and trees of inspected links

The decisions are compared with 'mayPerform' and 'covers', which don’t use the policy helpers of the program.
A grant without its ineffective permissions must get the same decisions as the whole one, which shows that a description may leave them out.
-}
module AuthorizationTests (authorizationTests) where

import Assertions (requireRight, valid)
import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.Bifunctor (first)
import Data.Either (isLeft, isRight)
import Data.Foldable (toList)
import Data.List (subsequences)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isNothing, maybeToList)
import Data.Set qualified as Set
import Data.Time (UTCTime, addUTCTime, nominalDay)
import Data.Tree (Tree (..))
import Eselsohr.Authorization
import Eselsohr.Capability
import Eselsohr.Id (CapabilityId)
import Eselsohr.Link
import Grants
import Numeric.Natural (Natural)
import System.Timeout (timeout)
import Test.Tasty (TestTree, localOption, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, QuickCheckTests (..), conjoin, counterexample, elements, forAll, oneof, sublistOf, testProperty, (===))

authorizationTests :: TestTree
authorizationTests = testGroup "Authorization" [tableTests, issuanceTests, managementTests, generatedTests]

------------------------------------------------------------------------
-- Permission table
------------------------------------------------------------------------

tableTests :: TestTree
tableTests =
    testGroup
        "Permission table"
        [ testCase "every operation agrees with the table for the owner, and for all permissions, scopes, and limits of a child" $
            forM_ ((root :| []) : map (:| [root]) actors) $ \path -> forM_ (operationsOf path) $ \operation ->
                assertEqual (show (path, operation)) (mayPerform path operation) (allows now path operation)
        , testCase "a link that only adds articles neither reads nor lets others read" $ do
            let contributor = actorWith (Set.fromList [AddArticles, Delegate]) (WholeCollection collectionA)
                path = contributor :| [root]
            decided now path (AddArticle collectionA) @?= Right ()
            decided now path (ReadArticlesIn (WholeCollection collectionA)) @?= Left OperationDenied
            decided now path (IssueChild (childOf contributor unused (Set.singleton ReadArticles) (at 50))) @?= Left (ChildChainRejected (InvalidEdge PermissionsIncreased))
        , testCase "the acting grant is checked again at the time of the decision, before the operation" $ do
            chain <- requireRight (validated now depth1Path)
            decide (addUTCTime (-picosecond) (at 90)) chain DescribeOwnGrant @?= Right ()
            decide (at 90) chain (error "the operation was evaluated") @?= Left (ActorChainRejected (InvalidEdge ChildExpired))
        ]
  where
    -- One child for each set of permissions, scope, state, and number of additions left.
    actors =
        [ (actorWith permissions scope){grantOneTime = state, grantAdditionsLeft = additions}
        | permissions <- map Set.fromList (subsequences (toList everyPermission))
        , scope <- [WholeCollection collectionA, OneArticle collectionA articleA, OneArticle collectionA articleB]
        , state <- [Nothing, Just Unopened, Just Opened]
        , additions <- if AddArticles `Set.member` permissions then [Nothing, Just 0, Just 1] else [Nothing]
        ]

actorWith :: Permissions -> Scope -> GrantSnapshot
actorWith permissions scope = (childOf root (numbered 2) permissions (at 100)){grantScope = scope}

{- | Whether the first grant of a path may perform one of its 'operationsOf'.
The new link and the managed one belong directly to this grant, unless the managed one is its own.
-}
mayPerform :: NonEmpty GrantSnapshot -> Operation -> Bool
mayPerform (actor :| above) operation = case operation of
    DescribeOwnGrant -> True
    OpenOwnGrant -> unopened
    _ | unopened -> False
    ReadArticlesIn scope -> has ReadArticles && inside scope
    AddArticle collection -> has AddArticles && inside (WholeCollection collection)
    RenameArticle collection article -> has ReadArticles && has ChangeTitles && inside (OneArticle collection article)
    TagArticle collection article -> has ReadArticles && has ChangeTags && inside (OneArticle collection article)
    ChangeArticleReadState collection article -> has ReadArticles && has ChangeReadState && inside (OneArticle collection article)
    DeleteArticle collection article -> has DeleteArticles && inside (OneArticle collection article)
    IssueChild child -> has Delegate && all passesOn (grantPermissions child)
    InspectDescendants -> has Delegate && has InspectLinks
    RevokeDescendants -> has Delegate && has RevokeLinks
    InspectLink link _ -> if link == grantId actor then owner else has Delegate && has InspectLinks
    RevokeLink link _ -> link /= grantId actor && has Delegate && has RevokeLinks
    DeleteCollection collection -> owner && collection == collectionA
  where
    owner = null above
    unopened = grantOneTime actor == Just Unopened
    has permission = permission `Set.member` grantPermissions actor
    passesOn permission = has permission && (permission /= AddArticles || isNothing (grantAdditionsLeft actor))
    inside scope = scope == grantScope actor || (grantScope actor == WholeCollection collectionA && scope `elem` [OneArticle collectionA articleA, OneArticle collectionA articleB])

------------------------------------------------------------------------
-- Issuing links
------------------------------------------------------------------------

issuanceTests :: TestTree
issuanceTests =
    testGroup
        "Issuing links"
        [ testCase "a grant at depth four issues nothing, so its permissions about links have no effect" $ do
            let paths = toList (NonEmpty.tails1 deepestPath)
                actors = map NonEmpty.head paths
                permitted operation = [allows now path (operation actor) | path@(actor :| _) <- paths]
            map grantDepth actors @?= [4, 3, 2, 1, 0]
            permitted (\actor -> IssueChild (childOf actor unused Set.empty (at 1))) @?= [False, True, True, True, True]
            permitted (const InspectDescendants) @?= [False, True, True, True, True]
            permitted (const RevokeDescendants) @?= [False, True, True, True, True]
            map effectivePermissions actors @?= [withoutLinks, everyPermission, everyPermission, everyPermission, everyPermission]
            map issuablePermissions actors @?= [Set.empty, withoutLinks, everyPermission, everyPermission, everyPermission]
        , testCase "without Delegate, the permissions about links have no effect" $ do
            let actor = depth1{grantPermissions = Set.delete Delegate everyPermission}
            effectivePermissions actor @?= withoutLinks
            issuablePermissions actor @?= Set.empty
        , testCase "a child is validated with the whole path of the acting grant" $ do
            let issued child = decided now depth1Path (IssueChild child)
            issued depth2 @?= Right ()
            issued depth2{grantId = grantId root} @?= Left (ChildChainRejected RepeatedGrantId)
            issued depth2{grantParentId = Just (grantId root)} @?= Left (ChildChainRejected (InvalidEdge ParentMismatch))
        , testCase "a child ends after the time of the decision" $ do
            chain <- requireRight (validated now depth1Path)
            decide (addUTCTime (-picosecond) (at 80)) chain (IssueChild depth2) @?= Right ()
            decide (at 80) chain (IssueChild depth2) @?= Left (ChildChainRejected (InvalidEdge ChildExpired))
        , testCase "a new one-time link is unopened" $ do
            decided now depth1Path (IssueChild depth2{grantOneTime = Just Unopened}) @?= Right ()
            decided now depth1Path (IssueChild depth2{grantOneTime = Just Opened}) @?= Left OperationDenied
        ]
  where
    withoutLinks = Set.difference everyPermission (Set.fromList [Delegate, InspectLinks, RevokeLinks])

------------------------------------------------------------------------
-- Managing links
------------------------------------------------------------------------

managementTests :: TestTree
managementTests =
    testGroup
        "Managing links"
        [ testCase "a path to a link needs the same acting grant and the same ancestors" $ do
            let onlyA = OneArticle collectionA articleA
            forM_
                [ [depth3, depth2{grantExpiresAt = Just (at 79)}, depth1, root]
                , [depth3{grantPermissions = Set.empty}, depth2{grantPermissions = Set.singleton Delegate}, depth1, root]
                , [depth3{grantScope = onlyA}, depth2{grantScope = onlyA}, depth1, root]
                , [depth3, depth2{grantOneTime = Just Opened}, depth1, root]
                , [depth3{grantPermissions = Set.empty}, depth2{grantAdditionsLeft = Just 1}, depth1, root]
                , [childOf depth1 (grantId depth3) Set.empty (at 50), depth1, root]
                , [depth3, depth2, depth1{grantExpiresAt = Just (at 89)}, root]
                , [depth3, depth2, depth1{grantParentId = Just unused}, root{grantId = unused}]
                ]
                $ \target -> do
                    assertBool "the path itself is invalid" (isRight (validateGrantStructure collectionA (grantId depth3) target))
                    forM_ [InspectLink, RevokeLink] $ \operation ->
                        decided now (depth2 :| [depth1, root]) (operation (grantId depth3) target) @?= Left OperationDenied
        , testCase "a path to a link has to be valid" $ do
            let managed operation path = decided now depth1Path (operation (grantId depth2) path)
            forM_ [InspectLink, RevokeLink] $ \operation -> do
                managed operation [] @?= Left (TargetChainRejected EmptyChain)
                managed operation [depth3, depth2, depth1, root] @?= Left (TargetChainRejected RequestedGrantMismatch)
                managed operation [depth2{grantScope = WholeCollection collectionB}, depth1, root] @?= Left (TargetChainRejected CollectionMismatch)
                managed operation [depth2, root] @?= Left (TargetChainRejected (InvalidEdge ParentMismatch))
                timeout 1000000 (managed operation (repeat depth2) @?= Left (TargetChainRejected ChainTooLong)) >>= (@?= Just ())
        , testCase "without the permission, a path isn’t looked at" $
            forM_ [InspectLink, RevokeLink] $ \operation ->
                decided now (actorWith (Set.singleton Delegate) (WholeCollection collectionA) :| [root]) (operation (grantId depth2) (error "the path was evaluated")) @?= Left OperationDenied
        , testCase "links in a cycle or with the identifier of the acting grant are denied" $ do
            let looped = depth2{grantParentId = Just (grantId depth3)}
                imitation = childOf depth1 (grantId depth1) everyPermission (at 50)
            forM_ [[looped, depth3], [depth3], [imitation], [depth2{grantParentId = Just (grantId depth2)}]] $ \links ->
                timeout 1000000 (evaluate (isLeft (inspected now depth1Path links))) >>= (@?= Just True)
        , testCase "an invalid link denies the whole list" $ do
            inspected now depth1Path [depth3, depth2] @?= Right [Node depth2 [Node depth3 []]]
            forM_ [depth2{grantExpiresAt = Just (at 91)}, depth2{grantDepth = 3}, depth2{grantScope = WholeCollection collectionB}] $ \invalid ->
                assertBool (show invalid) (isLeft (inspected now depth1Path [childOf depth1 (numbered 5) Set.empty (at 1), invalid]))
        ]

------------------------------------------------------------------------
-- Generated trees
------------------------------------------------------------------------

generatedTests :: TestTree
generatedTests =
    localOption (QuickCheckTests 500) $
        testGroup
            "Generated trees"
            [ testProperty "a grant manages exactly the links below it, also after they expired" $
                forAll genActor $ \(instant, tree, path@(actor :| _)) ->
                    let holds permission = permission `Set.member` grantPermissions actor
                        -- The deeper a grant is, the earlier it has expired, so it doesn’t outlive its parent.
                        expire grant = if grantDepth grant > grantDepth actor then grant{grantExpiresAt = Just (addUTCTime (negate (fromIntegral (grantDepth grant))) instant)} else grant
                     in conjoin
                            [ map (allows instant path) (managementOf target) === [holds InspectLinks && (below || link == root && actor == root), holds RevokeLinks && below]
                            | link :| above <- treePaths tree
                            , let below = actor `elem` above
                            , target <- [link :| above, fmap expire (link :| above)]
                            ]
            , testProperty "the links below a grant are listed as trees, in their order" $
                forAll genActor $ \(instant, tree, path@(actor :| _)) ->
                    let links = childrenOf actor tree
                        mayInspect = Set.fromList [Delegate, InspectLinks] `Set.isSubsetOf` grantPermissions actor && grantDepth actor < 4 && grantOneTime actor /= Just Unopened
                        listed = either (const Nothing) Just . inspected instant path
                     in (listed (concatMap toList links), listed (reverse (concatMap toList links))) === if mayInspect then (Just links, Just (map mirrored (reverse links))) else (Nothing, Nothing)
            , testProperty "another link among them, or a missing one between them, denies the whole list" $
                forAll genActor $ \(instant, tree, path@(actor :| _)) ->
                    let links = concatMap toList (childrenOf actor tree)
                        others = filter (`notElem` links) (toList tree)
                        parents = filter (\link -> Just (grantId link) `elem` map grantParentId links) links
                        withAnother = [take index links <> (other : drop index links) | other <- others, index <- [0 .. length links]]
                        withoutParent = [filter (/= parent) links | parent <- parents]
                     in conjoin [counterexample (show denied) (isLeft (inspected instant path denied)) | denied <- withAnother <> withoutParent]
            , testProperty "a grant may do whatever a grant below it may" $
                forAll genActor $ \(instant, tree, path) ->
                    conjoin
                        [ counterexample (show (ancestor, operation)) (allows instant ancestor operation)
                        | operation <- operationsWithoutLink <> concatMap managementOf (treePaths tree)
                        , allows instant path operation
                        , ancestor <- NonEmpty.tail (NonEmpty.tails1 path)
                        ]
            , testProperty "a requested link is issued exactly if the acting grant covers it, and never outlives this grant" $
                forAll genActor $ \(instant, _, path@(actor :| _)) -> forAll (genRequest actor) $ \(days, additions, request) ->
                    let child = proposeChild instant actor unused request
                        requestedEnd = addUTCTime (fromInteger days * nominalDay) instant
                     in counterexample (show child) $
                            conjoin
                                [ allows instant path (IssueChild child) === covers actor request
                                , grantExpiresAt child === Just (minimum (requestedEnd : maybeToList (grantExpiresAt actor)))
                                , grantOneTime child === if requestedOneTime request then Just Unopened else Nothing
                                , grantAdditionsLeft child === if AddArticles `Set.member` requestedPermissions request then additions else Nothing
                                ]
            , testProperty "the issuable permissions of a grant are the ones that are effective in a child, once it is opened" $
                forAll genActor $ \(instant, _, actor :| above) ->
                    let issued permissions = allows instant (actor{grantOneTime = Nothing} :| above) (IssueChild (child permissions))
                        child permissions = childOf actor unused permissions (addUTCTime 0.5 instant)
                        possible = Set.filter (issued . Set.singleton) everyPermission
                        issuable = issuablePermissions actor
                     in conjoin
                            [ issuable === effectivePermissions (child possible)
                            , effectivePermissions (child issuable) === issuable
                            , issued issuable === not (null possible)
                            ]
            , testProperty "a grant without its ineffective permissions gets the same decisions" $
                forAll genActor $ \(instant, tree, path@(actor :| _)) -> forAll (genRequest actor) $ \(_, _, request) ->
                    let reduced grant = if grant == actor then actor{grantPermissions = effectivePermissions actor} else grant
                        operations change = OpenOwnGrant : IssueChild (proposeChild instant actor unused request) : operationsWithoutLink <> concatMap (managementOf . fmap change) (treePaths tree)
                     in map (allows instant (fmap reduced path)) (operations reduced) === map (allows instant path) (operations id)
            ]

-- | A tree, and the path of one of its grants, rather of a deep one.
genActor :: Gen (UTCTime, Tree GrantSnapshot, NonEmpty GrantSnapshot)
genActor = do
    (instant, tree) <- genTree
    (instant,tree,) <$> elements (concatMap (\path -> replicate (length path) path) (treePaths tree))

-- | A request with its lifetime in days and its limit of additions, whose permissions are often within those of the acting grant.
genRequest :: GrantSnapshot -> Gen (Integer, Maybe Natural, LinkRequest)
genRequest actor = do
    permissions <- Set.fromList <$> oneof [sublistOf (toList (grantPermissions actor)), sublistOf (toList everyPermission)]
    scope <- elements [LinkToCollection, LinkToArticle articleA, LinkToArticle articleB]
    days <- elements [1 .. 20]
    oneTime <- elements [False, True]
    additions <- elements [Nothing, Just 1, Just 2, Just 1000]
    pure (days, additions, LinkRequest permissions scope (valid (mkLifetime days)) Nothing oneTime (valid . mkAdditionLimit . toInteger <$> additions))

-- | Whether a grant allows a link with the requested permissions and scope.
covers :: GrantSnapshot -> LinkRequest -> Bool
covers actor request =
    grantOneTime actor /= Just Unopened
        && Delegate `Set.member` grantPermissions actor
        && grantDepth actor < 4
        && all (`Set.member` grantPermissions actor) (requestedPermissions request)
        && (AddArticles `Set.notMember` requestedPermissions request || isNothing (grantAdditionsLeft actor))
        && case (grantScope actor, requestedScope request) of
            (WholeCollection _, _) -> True
            (OneArticle _ held, LinkToArticle article) -> article == held
            (OneArticle _ _, LinkToCollection) -> False

------------------------------------------------------------------------
-- Decisions and operations
------------------------------------------------------------------------

validated :: UTCTime -> NonEmpty GrantSnapshot -> Either PolicyError ValidChain
validated instant path = first ActorChainRejected $ validateChain instant collectionA (grantId (NonEmpty.head path)) (toList path)

decided :: UTCTime -> NonEmpty GrantSnapshot -> Operation -> Either PolicyError ()
decided instant path operation = validated instant path >>= \chain -> decide instant chain operation

allows :: UTCTime -> NonEmpty GrantSnapshot -> Operation -> Bool
allows instant path = isRight . decided instant path

inspected :: UTCTime -> NonEmpty GrantSnapshot -> [GrantSnapshot] -> Either PolicyError [Tree GrantSnapshot]
inspected instant path links = validated instant path >>= \chain -> inspectBelow chain id links

-- | Everything that a grant can try, with a child that has no permission, one that adds articles, and its own link.
operationsOf :: NonEmpty GrantSnapshot -> [Operation]
operationsOf path@(actor :| _) =
    [OpenOwnGrant, IssueChild child, IssueChild child{grantPermissions = Set.singleton AddArticles}] <> operationsWithoutLink <> managementOf (NonEmpty.cons child path) <> managementOf path
  where
    child = childOf actor unused Set.empty (at 50)

-- | The operations that mean the same for each grant.
operationsWithoutLink :: [Operation]
operationsWithoutLink =
    [DescribeOwnGrant, InspectDescendants, RevokeDescendants]
        <> concat [[ReadArticlesIn (WholeCollection collection), AddArticle collection, DeleteCollection collection] | collection <- [collectionA, collectionB]]
        <> concat
            [ [ReadArticlesIn (OneArticle collection article), RenameArticle collection article, TagArticle collection article, ChangeArticleReadState collection article, DeleteArticle collection article]
            | collection <- [collectionA, collectionB]
            , article <- [articleA, articleB]
            ]

managementOf :: NonEmpty GrantSnapshot -> [Operation]
managementOf path = [operation (grantId (NonEmpty.head path)) (toList path) | operation <- [InspectLink, RevokeLink]]

depth1Path :: NonEmpty GrantSnapshot
depth1Path = depth1 :| [root]

-- | An identifier that no grant of a tree has.
unused :: CapabilityId
unused = numbered 100

-- | The trees directly below a grant.
childrenOf :: GrantSnapshot -> Tree GrantSnapshot -> [Tree GrantSnapshot]
childrenOf grant (Node value children)
    | value == grant = children
    | otherwise = concatMap (childrenOf grant) children

mirrored :: Tree a -> Tree a
mirrored (Node value children) = Node value (map mirrored (reverse children))
