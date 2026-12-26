{- |
Module      : Authorization
Description : Operation permissions and target relationship tests

The decisions are compared with a permission table that doesn’t use the policy helpers of the production code.
A grant without its ineffective permissions must get the same decisions as the whole one, which shows that a description may leave them out.
-}
module Authorization (authorizationTests) where

import Control.Exception (evaluate)
import Control.Monad (forM, forM_)
import Data.Bifunctor (first)
import Data.Either (isLeft)
import Data.Foldable (toList)
import Data.List (subsequences, tails)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isNothing, mapMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (Day (..), NominalDiffTime, UTCTime (..), addUTCTime, diffUTCTime, nominalDay)
import Data.Tree (Tree (..))
import Eselsohr.Authorization
import Eselsohr.Capability
import Eselsohr.Id
import Eselsohr.Link
import Numeric.Natural (Natural)
import System.Timeout (timeout)
import Test.Tasty (TestTree, localOption, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, QuickCheckTests (..), chooseInt, chooseInteger, conjoin, counterexample, elements, forAll, oneof, sublistOf, testProperty, (===))

authorizationTests :: TestTree
authorizationTests = localOption (QuickCheckTests 500) $ case fixtures of
    Left err -> testCase "policy fixtures" (assertFailure (show err))
    Right f -> testGroup "Authorization" [permissionTable f, examples f, structureExamples f, properties f]

------------------------------------------------------------------------
-- Permission table
------------------------------------------------------------------------

permissionTable :: Fixtures -> TestTree
permissionTable f =
    testGroup
        "Permission table"
        [ testCase "every operation agrees with the table over all 512 permission sets, also for one-time and limited grants" $
            forM_ allRights $ \rights -> forM_ scopes $ \scope -> forM_ [Nothing, Just Unopened, Just Opened] $ \state -> forM_ (limits rights) $ \additions -> do
                let path = withAdditions additions (inState state (actorPath f rights scope))
                forM_ (cases f path) $ \(operation, expected) ->
                    assertEqual (show (rights, scope, state, additions, operation)) expected (policy now path operation == Right ())
        , -- What holds for one permission holds for several, which are removed one after the other.
          testCase "removing a permission never enables an operation when shared grants agree" $
            forM_ allRights $ \strong -> forM_ [Set.delete permission strong | permission <- Set.toList strong] $ \weak ->
                forM_ scopes $ \scope -> forM_ (limits strong) $ \additions -> do
                    let strongPath = withAdditions additions (actorPath f strong scope)
                        -- A limit without AddArticles would deny everything.
                        weakPath = withAdditions (if AddArticles `Set.member` weak then additions else Nothing) (actorPath f weak scope)

                    policy now weakPath DescribeOwnGrant @?= Right ()
                    forM_ (zip (cases f strongPath) (cases f weakPath)) $ \((strongOp, _), (weakOp, _)) ->
                        assertBool
                            (show (strong, weak, scope, additions, weakOp))
                            (policy now weakPath weakOp /= Right () || policy now strongPath strongOp == Right ())
        ]
  where
    allRights = map Set.fromList (subsequences [minBound .. maxBound])
    limits rights = if AddArticles `Set.member` rights then [Nothing, Just 0, Just 1] else [Nothing]
    scopes = [WholeCollection (collectionA f), OneArticle (collectionA f) (articleA f), OneArticle (collectionA f) (articleB f)]

cases :: Fixtures -> NonEmpty GrantSnapshot -> [(Operation, Bool)]
cases f path = [(DescribeOwnGrant, True), (OpenOwnGrant, unopened)] ++ map (fmap (not unopened &&)) (usableCases f path)
  where
    unopened = grantOneTime (NonEmpty.head path) == Just Unopened

usableCases :: Fixtures -> NonEmpty GrantSnapshot -> [(Operation, Bool)]
usableCases f path =
    [ (ReadArticlesIn whole, has ReadArticles && wholeScope)
    , (ReadArticlesIn foreignWhole, False)
    , (AddArticle (collectionA f), has AddArticles && wholeScope)
    , (AddArticle (collectionB f), False)
    ]
        ++ concat
            [ [ (ReadArticlesIn (OneArticle collection article), has ReadArticles && inside collection article)
              , (RenameArticle collection article, has ReadArticles && has ChangeTitles && inside collection article)
              , (TagArticle collection article, has ReadArticles && has ChangeTags && inside collection article)
              , (ChangeArticleReadState collection article, has ReadArticles && has ChangeReadState && inside collection article)
              , (DeleteArticle collection article, has DeleteArticles && inside collection article)
              ]
            | collection <- [collectionA f, collectionB f]
            , article <- [articleA f, articleB f]
            ]
        ++ [ (IssueChild child, has Delegate)
           , (IssueChild child{grantPermissions = Set.singleton AddArticles}, has Delegate && has AddArticles && isNothing (grantAdditionsLeft actor))
           , (InspectDescendants, has InspectLinks && has Delegate)
           , (RevokeDescendants, has RevokeLinks && has Delegate)
           , (InspectLink (grantId child) target, has InspectLinks && has Delegate)
           , (RevokeLink (grantId child) target, has RevokeLinks && has Delegate)
           , (InspectLink (grantId actor) grants, False)
           , (RevokeLink (grantId actor) grants, False)
           , (DeleteCollection (collectionA f), False)
           , (DeleteCollection (collectionB f), False)
           ]
  where
    actor = NonEmpty.head path
    grants = NonEmpty.toList path
    child = childOf (childId f) Set.empty (at 50) actor
    target = child : grants
    whole = WholeCollection (collectionA f)
    foreignWhole = WholeCollection (collectionB f)
    has permission = permission `Set.member` grantPermissions actor
    wholeScope = grantScope actor == whole
    inside collection article =
        collection == collectionA f && case grantScope actor of
            WholeCollection _ -> True
            OneArticle _ scopedArticle -> article == scopedArticle

------------------------------------------------------------------------
-- Examples
------------------------------------------------------------------------

examples :: Fixtures -> TestTree
examples f =
    testGroup
        "Examples"
        [ testCase "a grant with every permission issues links unless it is at depth four" $ do
            lifetime <- either (assertFailure . show) pure (mkLifetime 1)
            forM_ (treePaths (standardTree f)) $ \path -> do
                let actor' = NonEmpty.head path
                    proposed = proposeChild now actor' (otherRootId f) (LinkRequest allPermissions LinkToCollection lifetime Nothing False Nothing)
                (grantDepth actor', policy now path (IssueChild proposed) == Right ()) @?= (grantDepth actor', grantDepth actor' < 4)
        , testCase "the permissions about links have an effect only with Delegate and above depth four, and for a child above depth three" $
            forM_ (treePaths (standardTree f)) $ \path -> do
                let actor' = NonEmpty.head path
                    aboutLinks = Set.fromList [Delegate, InspectLinks, RevokeLinks]
                    withoutDelegate = actor'{grantPermissions = Set.delete Delegate allPermissions}
                    left depth = if grantDepth actor' < depth then allPermissions else Set.difference allPermissions aboutLinks
                (grantDepth actor', effectivePermissions actor') @?= (grantDepth actor', left 4)
                (grantDepth actor', issuablePermissions actor') @?= (grantDepth actor', if grantDepth actor' == 4 then Set.empty else left 3)
                (effectivePermissions withoutDelegate, issuablePermissions withoutDelegate) @?= (Set.difference allPermissions aboutLinks, Set.empty)
        , testCase "a grant without permissions may describe itself until it expires" $ do
            let path = actorPath f Set.empty articleScope
            policy now path DescribeOwnGrant @?= Right ()
            case checked now path of
                Left err -> assertFailure (show err)
                Right checkedActor -> decide (at 1000) checkedActor DescribeOwnGrant @?= Left (ActorChainRejected (InvalidEdge ChildExpired))
        , testCase "delete-only access deletes in scope but cannot read or edit" $ do
            let path = actorPath f (Set.singleton DeleteArticles) articleScope
            policy now path (DeleteArticle collection article) @?= Right ()
            forM_ [ReadArticlesIn articleScope, RenameArticle collection article, TagArticle collection article, ChangeArticleReadState collection article, DeleteArticle collection (articleB f)] $ \operation ->
                policy now path operation @?= Left OperationDenied
        , testCase "add-only access does not read or mint Read authority" $ do
            let path = actorPath f (Set.fromList [AddArticles, Delegate]) whole
                contributor = NonEmpty.head path
            policy now path (AddArticle collection) @?= Right ()
            policy now path (ReadArticlesIn whole) @?= Left OperationDenied
            policy now path (IssueChild (childOf (childId f) (Set.singleton ReadArticles) (at 50) contributor)) @?= Left (ChildChainRejected (InvalidEdge PermissionsIncreased))
        , testCase "the owner can inspect its root and delete only its own collection" $ do
            policy now owner (InspectLink (grantId root) [root]) @?= Right ()
            policy now owner (RevokeLink (grantId root) [root]) @?= Left OperationDenied
            policy now owner (DeleteCollection collection) @?= Right ()
            policy now owner (DeleteCollection (collectionB f)) @?= Left OperationDenied
            policy now full (DeleteCollection collection) @?= Left OperationDenied
        , testCase "direct and deeper descendants are manageable by holder and owner" $
            forM_ [child :| grants, grandchild :| (child : grants)] $ \target ->
                forM_ [full, owner] $ \holderPath -> forM_ (management target) $ \operation ->
                    policy now holderPath operation @?= Right ()
        , testCase "delegated management denies self, ancestors, and siblings" $ do
            let sibling = childOf (siblingId f) Set.empty (at 50) root
            forM_ [full, owner, sibling :| [root]] $ \target ->
                forM_ (management target) $ \operation -> policy now full operation @?= Left OperationDenied
        , testCase "InspectLinks and RevokeLinks do not permit reading articles" $ do
            let path = actorPath f (Set.fromList [Delegate, InspectLinks, RevokeLinks]) whole
                target = childOf (childId f) Set.empty (at 50) (NonEmpty.head path) :| NonEmpty.toList path
            forM_ (management target) $ \operation -> policy now path operation @?= Right ()
            policy now path (ReadArticlesIn whole) @?= Left OperationDenied
        , testCase "expired targets and intermediate descendants remain manageable" $ do
            let expiredChild = child{grantExpiresAt = Just (at (-10))}
                expiredGrandchild = grandchild{grantExpiresAt = Just (at (-20))}
            forM_ [expiredChild :| grants, expiredGrandchild :| (expiredChild : grants)] $ \target ->
                forM_ (management target) $ \operation -> policy now full operation @?= Right ()
        , testCase "an unopened grant with every permission can only be described and opened, until it expires" $ do
            let unopened = inState (Just Unopened) full
            forM_ [DescribeOwnGrant, OpenOwnGrant] $ \operation -> policy now unopened operation @?= Right ()
            forM_ (IssueChild child : filter (/= DescribeOwnGrant) (fixtureOperations f) ++ concatMap management [child :| grants, full, owner]) $ \operation ->
                policy now unopened operation @?= Left OperationDenied
            case checked now unopened of
                Left err -> assertFailure (show err)
                Right checkedActor -> decide (at 100) checkedActor OpenOwnGrant @?= Left (ActorChainRejected (InvalidEdge ChildExpired))
        , testCase "only an unopened grant can be opened" $
            forM_ [inState (Just Opened) full, full, owner] $
                \path -> policy now path OpenOwnGrant @?= Left OperationDenied
        , testCase "a new link can be unopened, but not opened" $ do
            policy now full (IssueChild child{grantOneTime = Just Unopened}) @?= Right ()
            policy now full (IssueChild child{grantOneTime = Just Opened}) @?= Left OperationDenied
        , testCase "a grant with limited additions may add, also if none is left, but can’t pass this on" $ do
            forM_ [0, 1, 1000] $ \left -> do
                let limited = withAdditions (Just left) full
                    acting = NonEmpty.head limited
                policy now limited (AddArticle collection) @?= Right ()
                issuablePermissions acting @?= Set.delete AddArticles allPermissions
                policy now limited (IssueChild child{grantPermissions = issuablePermissions acting}) @?= Right ()
                forM_ [Nothing, Just 1] $ \additions ->
                    policy now limited (IssueChild child{grantAdditionsLeft = additions}) @?= Left (ChildChainRejected (InvalidEdge PermissionsIncreased))
            policy now full (IssueChild child{grantAdditionsLeft = Just 1}) @?= Right ()
        , testCase "one-time links are manageable in both states, but nothing below an unopened one is" $ do
            forM_ [Unopened, Opened] $ \state -> do
                let target = inState (Just state) (child :| grants)
                forM_ [full, owner] $ \holderPath -> forM_ (management target) $ \operation ->
                    policy now holderPath operation @?= Right ()
                inspected now full [NonEmpty.head target] @?= Right [Node (NonEmpty.head target) []]
            let unopened = child{grantOneTime = Just Unopened}
            forM_ (management (grandchild :| unopened : grants)) $ \operation ->
                policy now full operation @?= Left (TargetChainRejected (InvalidEdge ParentUnopened))
            inspected now full [grandchild, unopened] @?= Left (TargetChainRejected (InvalidEdge ParentUnopened))
        , testCase "the supplied decision time rechecks the actor before the operation" $
            case checked now full of
                Left err -> assertFailure (show err)
                Right checkedActor -> do
                    let expiryFailure = Left (ActorChainRejected (InvalidEdge ChildExpired))
                        operation = InspectLink (grantId child) (child : grants)

                    decide (addUTCTime (-picosecond) (at 100)) checkedActor operation @?= Right ()
                    decide (at 100) checkedActor operation @?= expiryFailure
                    decide (at 101) checkedActor operation @?= expiryFailure
                    decide (at 100) checkedActor (error "operation forced") @?= expiryFailure
                    chainCheckedAt checkedActor @?= now
        , testCase "management requires matching fields for the acting grant and all shared ancestors" $ do
            let changedRoot = root{grantId = otherRootId f}
                changedActor = actor{grantParentId = Just (grantId changedRoot)}
                targets =
                    [ child :| [actor{grantExpiresAt = Just (at 99)}, root]
                    , child{grantPermissions = Set.empty} :| [actor{grantPermissions = Set.delete ChangeTitles allPermissions}, root]
                    , child :| [changedActor, changedRoot]
                    , child{grantScope = articleScope} :| [actor{grantScope = articleScope}, root]
                    , childOf (childId f) Set.empty (at 50) changedRoot :| [changedRoot]
                    ]

            forM_ targets $ \target -> do
                assertBool "target is structurally valid" (not (isLeft (structure target)))
                forM_ (management target) $ \operation -> policy now full operation @?= Left OperationDenied
        , testCase "target IDs, collections, and complete ancestry are checked" $ do
            policy now full (InspectLink (siblingId f) (child : grants)) @?= Left (TargetChainRejected RequestedGrantMismatch)
            policy now full (InspectLink (grantId child) (child{grantScope = WholeCollection (collectionB f)} : grants)) @?= Left (TargetChainRejected CollectionMismatch)
            policy now full (InspectLink (grantId child) []) @?= Left (TargetChainRejected EmptyChain)
            policy now full (RevokeLink (grantId child) [child, actor]) @?= Left (TargetChainRejected MissingRoot)
            policy now full (RevokeLink (grantId child) [child, root]) @?= Left (TargetChainRejected (InvalidEdge ParentMismatch))
        , testCase "missing management permissions deny before examining target paths" $ do
            let path = actorPath f (Set.singleton Delegate) whole
            policy now path (InspectLink (childId f) (error "target forced")) @?= Left OperationDenied
            policy now path (RevokeLink (childId f) (error "target forced")) @?= Left OperationDenied
        , testCase "issuance validates the full extended chain" $ do
            policy now full (IssueChild child) @?= Right ()
            policy now full (IssueChild child{grantId = grantId root}) @?= Left (ChildChainRejected RepeatedGrantId)
            policy now full (IssueChild child{grantParentId = Just (grantId root)}) @?= Left (ChildChainRejected (InvalidEdge ParentMismatch))
            policy now full (IssueChild child{grantExpiresAt = Just now}) @?= Left (ChildChainRejected (InvalidEdge ChildExpired))
            policy now full (IssueChild child{grantExpiresAt = Just (at 101)}) @?= Left (ChildChainRejected (InvalidEdge ChildOutlivesParent))
            policy now full (IssueChild child{grantExpiresAt = Nothing}) @?= Left (ChildChainRejected (InvalidEdge InvalidChild))

            let narrowed = actorPath f allPermissions articleScope
            policy now narrowed (IssueChild child) @?= Left (ChildChainRejected (InvalidEdge ScopeWidened))
        , testCase "links in a cycle or with the identifier of the acting grant are denied" $ do
            let looped = child{grantParentId = Just (grantId grandchild)}
                imitation = childOf (grantId actor) allPermissions (at 50) actor
            forM_ [[looped, grandchild], [grandchild], [imitation], [child{grantParentId = Just (grantId child)}]] $ \links ->
                timeout 1000000 (evaluate (isLeft (inspected now full links))) >>= (@?= Just True)
        , testCase "a link beyond its parent denies the whole list" $ do
            fmap (map (fmap grantId)) (inspected now full [grandchild, child]) @?= Right [Node (grantId child) [Node (grantId grandchild) []]]
            forM_ [child{grantExpiresAt = Just (at 101)}, child{grantDepth = 3}, child{grantScope = WholeCollection (collectionB f)}] $ \malformed ->
                assertBool (show malformed) (isLeft (inspected now full [childOf (siblingId f) Set.empty (at 1) actor, malformed]))
        , testCase "depth four cannot issue another child even with Delegate" $ do
            let path = NonEmpty.reverse (leftPath (standardTree f))
                next = childOf (otherRootId f) Set.empty (at 1) (NonEmpty.head path)
            policy now path (IssueChild next) @?= Left (ChildChainRejected ChainTooLong)
        ]
  where
    collection = collectionA f
    article = articleA f
    whole = WholeCollection collection
    articleScope = OneArticle collection article
    root = rootGrant f
    owner = root :| []
    full = actorPath f allPermissions whole
    actor = NonEmpty.head full
    grants = NonEmpty.toList full
    child = childOf (childId f) allPermissions (at 50) actor
    grandchild = childOf (grandchildId f) Set.empty (at 25) child
    structure target = validateGrantStructure collection (grantId (NonEmpty.head target)) (NonEmpty.toList target)

------------------------------------------------------------------------
-- Structural validation
------------------------------------------------------------------------

structureExamples :: Fixtures -> TestTree
structureExamples f =
    testGroup
        "Structural validation"
        [ testCase "expired grants are allowed but children still need deadlines no later than their parents'" $ do
            let expiredActor = actor{grantExpiresAt = Just (at (-10))}
                expiredChild = child{grantExpiresAt = Just (at (-20))}

            check [expiredChild, expiredActor, root] @?= Right (expiredChild :| [expiredActor, root])
            check [child{grantExpiresAt = Just (at (-9))}, expiredActor, root] @?= Left (InvalidEdge ChildOutlivesParent)
            check [child{grantExpiresAt = Nothing}, expiredActor, root] @?= Left (InvalidEdge InvalidChild)
            check [child, actor, root{grantExpiresAt = Just (at (-1))}] @?= Left InvalidRoot
        , testCase "all non-time attenuation rules still apply" $ do
            check [child{grantScope = OneArticle (collectionB f) (articleA f)}, actor, root] @?= Left CollectionMismatch
            check [child{grantDepth = 4}, actor, root] @?= Left (InvalidEdge DepthMismatch)
            check [child, actor{grantPermissions = Set.delete Delegate allPermissions}, root] @?= Left (InvalidEdge DelegateRequired)
            check [child{grantPermissions = allPermissions}, actor{grantPermissions = Set.singleton Delegate}, root] @?= Left (InvalidEdge PermissionsIncreased)
            check [child, actor{grantScope = OneArticle (collectionA f) (articleA f)}, root] @?= Left (InvalidEdge ScopeWidened)
            check [child{grantParentId = Just (grantId child)}, actor, root] @?= Left (InvalidEdge InvalidChild)
            check [child, actor, actor] @?= Left RepeatedGrantId
        , testCase "structural and management traversal remain bounded before inspecting contents" $
            forM_ [repeat root, replicate 6 (error "grant evaluated") ++ error "tail forced"] $ \path -> do
                timeout 1000000 (evaluate (check path)) >>= (@?= Just (Left ChainTooLong))
                forM_ [InspectLink, RevokeLink] $ \operation ->
                    timeout 1000000 (evaluate (policy now full (operation (grantId child) path))) >>= (@?= Just (Left (TargetChainRejected ChainTooLong)))
        ]
  where
    full = actorPath f allPermissions (WholeCollection (collectionA f))
    actor = NonEmpty.head full
    root = rootGrant f
    child = childOf (childId f) Set.empty (at 50) actor
    check = validateGrantStructure (collectionA f) (grantId child)

------------------------------------------------------------------------
-- Properties
------------------------------------------------------------------------

properties :: Fixtures -> TestTree
properties f =
    testGroup
        "Properties"
        [ testProperty "every generated valid path remains structurally valid after expiry" $
            forAll (genTree f) $ \(instant, tree) ->
                conjoin
                    [ let expired = fmap (\grant -> grant{grantExpiresAt = addUTCTime (-2000000) <$> grantExpiresAt grant}) path
                          requested = grantId (NonEmpty.head path)
                          grants = NonEmpty.toList expired
                       in counterexample
                            (show expired)
                            ( validateGrantStructure (collectionA f) requested grants == Right expired
                                && (grantDepth (NonEmpty.head path) == 0 || isLeft (validateChain instant (collectionA f) requested grants))
                            )
                    | path <- treePaths tree
                    ]
        , testProperty "generated paths follow article policy, can be opened if they are unopened, and recheck expiration" $
            forAll (genTree f) $ \(instant, tree) ->
                conjoin
                    [ counterexample (show path) $
                        let actor = NonEmpty.head path
                            unopened = grantOneTime actor == Just Unopened
                            mayRead = ReadArticles `Set.member` grantPermissions actor && not unopened
                            operation = ReadArticlesIn (grantScope actor)
                            expired = grantDepth actor > 0
                         in (policy instant path operation == Right ()) == mayRead
                                && (policy instant path OpenOwnGrant == Right ()) == unopened
                                && case checked instant path of
                                    Left _ -> False
                                    Right chain -> if expired then isLeft (decide (addUTCTime 1000001 instant) chain operation) else decide (addUTCTime 1000001 instant) chain operation == Right ()
                    | path <- treePaths tree
                    ]
        , testProperty "generated management decisions agree with tree relationships, including expired targets" $
            forAll (genTree f) $ \(instant, tree) -> forAll (elements (treePaths tree)) $ \actorPath' ->
                forAll (elements (treePaths tree)) $ \targetPath ->
                    let actor = NonEmpty.head actorPath'
                        actorGrants = NonEmpty.toList actorPath'
                        targetGrants = NonEmpty.toList targetPath
                        descendant = grantId actor `elem` map grantId (NonEmpty.tail targetPath)
                        ownRoot = actorGrants == targetGrants && grantDepth actor == 0
                        mayInspect = InspectLinks `Set.member` grantPermissions actor && (descendant || ownRoot)
                        mayRevoke = RevokeLinks `Set.member` grantPermissions actor && descendant
                        expireBelow grant = if grantDepth grant > grantDepth actor then grant{grantExpiresAt = Just (addUTCTime (negate (fromIntegral (grantDepth grant))) instant)} else grant
                        expiredPath = map expireBelow targetGrants
                        requested = grantId (NonEmpty.head targetPath)
                     in conjoin
                            [ (policy instant actorPath' (operation requested target) == Right ()) === expected
                            | (operation, expected) <- [(InspectLink, mayInspect), (RevokeLink, mayRevoke)]
                            , target <- [targetGrants, expiredPath]
                            ]
        , testProperty "the inspected links are the subtrees of the acting grant, and nothing else can be among them" $
            forAll (genTree f) $ \(instant, tree) -> forAll (elements (zip (treePaths tree) (subtrees tree))) $ \(path, Node actor below) ->
                let links = concatMap toList below
                    result = inspected instant path
                    others = filter ((`notElem` map grantId links) . grantId) (toList tree)
                    allowed = Set.fromList [Delegate, InspectLinks] `Set.isSubsetOf` grantPermissions actor && grantDepth actor < 4 && grantOneTime actor /= Just Unopened
                 in conjoin $
                        [ either (const Nothing) Just (result links) === if allowed then Just below else Nothing
                        , either (const Nothing) Just (result (reverse links)) === if allowed then Just (map mirrored (reverse below)) else Nothing
                        ]
                            <> [counterexample (show other) (isLeft (result (before <> (other : after)))) | other <- others, index <- [0 .. length links], let (before, after) = splitAt index links]
                            <> [counterexample (show parent) (isLeft (result (filter (/= parent) links))) | parent <- links, any ((== Just (grantId parent)) . grantParentId) links]
        , testProperty "ancestors may perform every operation their descendants may" $
            forAll (genTree f) $ \(instant, tree) -> forAll (elements (treePaths tree)) $ \path ->
                forAll (chooseInteger (0, 1000001)) $ \offset ->
                    let decisionTime = addUTCTime (fromInteger offset) instant
                        allowed actorPath' operation = policy decisionTime actorPath' operation == Right ()
                        -- Issuance is excluded because a proposed child names its acting parent, and the opening because it is about the acting grant.
                        operations = fixtureOperations f ++ concatMap management (treePaths tree)
                     in conjoin
                            [ counterexample (show (ancestor, operation)) (allowed ancestor operation)
                            | ancestor <- mapMaybe NonEmpty.nonEmpty . drop 1 . tails $ NonEmpty.toList path
                            , operation <- operations
                            , allowed path operation
                            ]
        , testProperty "a requested link is issued exactly if the acting grant covers it, and never outlives this grant" $
            forAll (genTree f) $ \(instant, tree) -> forAll (elements (treePaths tree)) $ \path ->
                let actor = NonEmpty.head path
                 in forAll (genRequest f actor) $ \(days, additions, request) ->
                        let child = proposeChild instant actor (otherRootId f) request
                            requested = addUTCTime (fromInteger days * nominalDay) instant
                            deadlines = requested : maybeToList (grantExpiresAt actor)
                         in counterexample (show child) $
                                conjoin
                                    [ (policy instant path (IssueChild child) == Right ()) === covers actor request
                                    , grantExpiresAt child === Just (minimum deadlines)
                                    , grantOneTime child === if requestedOneTime request then Just Unopened else Nothing
                                    , grantAdditionsLeft child === if AddArticles `Set.member` requestedPermissions request then additions else Nothing
                                    ]
        , testProperty "a grant without its ineffective permissions gets the same decisions" $
            forAll (genTree f) $ \(instant, tree) -> forAll (elements (treePaths tree)) $ \path ->
                let actor = NonEmpty.head path
                    reduced = actor{grantPermissions = effectivePermissions actor}
                    reduce = fmap (\grant -> if grantId grant == grantId actor then reduced else grant)
                 in forAll (genRequest f actor) $ \(_, _, request) ->
                        let issuance = IssueChild (proposeChild instant actor (otherRootId f) request)
                            operations grants = OpenOwnGrant : issuance : fixtureOperations f ++ concatMap (management . grants) (treePaths tree)
                            allowed path' operation = policy instant path' operation == Right ()
                         in conjoin
                                [ counterexample (show whole) (allowed path whole === allowed (reduce path) part)
                                | (whole, part) <- zip (operations id) (operations reduce)
                                ]
        , testProperty "a usable grant with Delegate among its effective permissions can issue the issuable ones, and a child has no other effective ones" $
            forAll (genTree f) $ \(instant, tree) ->
                conjoin
                    [ counterexample (show actor) $
                        conjoin
                            [ (policy instant path (IssueChild (child issuable)) == Right ()) === (mayIssue && grantOneTime actor /= Just Unopened)
                            , issuable === if mayIssue then effectivePermissions (child inheritable) else Set.empty
                            , effectivePermissions (child issuable) === issuable
                            ]
                    | path <- treePaths tree
                    , let actor = NonEmpty.head path
                          child rights = childOf (otherRootId f) rights (addUTCTime 0.5 instant) actor
                          issuable = issuablePermissions actor
                          inheritable = (if isNothing (grantAdditionsLeft actor) then id else Set.delete AddArticles) (grantPermissions actor)
                          mayIssue = Delegate `Set.member` effectivePermissions actor
                    ]
        , testProperty "corrupting any generated target ancestor is rejected" $
            forAll (genTree f) $ \(instant, tree) ->
                conjoin
                    [ counterexample (show corrupted) (isLeft (policy instant (rootLabel tree :| []) (InspectLink requested corrupted)))
                    | path <- treePaths tree
                    , let grants = NonEmpty.toList path
                          requested = grantId (NonEmpty.head path)
                    , index <- [0 .. length grants - 1]
                    , corrupted <-
                        [ take index grants ++ drop (index + 1) grants
                        , changeAt index (\grant -> grant{grantDepth = maxBound}) grants
                        , changeAt index (\grant -> grant{grantParentId = Just (grantId grant)}) grants
                        , changeAt index (\grant -> grant{grantScope = WholeCollection (collectionB f)}) grants
                        , changeAt index (\grant -> grant{grantAdditionsLeft = Just 1001}) grants
                        ]
                            <> [changeAt index (\grant -> grant{grantOneTime = Just Unopened}) grants | index > 0]
                    ]
        ]

------------------------------------------------------------------------
-- Policy helpers and fixtures
------------------------------------------------------------------------

checked :: UTCTime -> NonEmpty GrantSnapshot -> Either PolicyError ValidChain
checked instant path = first ActorChainRejected $ validateChain instant collection (grantId actor) (NonEmpty.toList path)
  where
    actor = NonEmpty.head path
    collection = case grantScope actor of
        WholeCollection identifier -> identifier
        OneArticle identifier _ -> identifier

policy :: UTCTime -> NonEmpty GrantSnapshot -> Operation -> Either PolicyError ()
policy instant path operation = checked instant path >>= \chain -> decide instant chain operation

inspected :: UTCTime -> NonEmpty GrantSnapshot -> [GrantSnapshot] -> Either PolicyError [Tree GrantSnapshot]
inspected instant path links = checked instant path >>= \chain -> inspectBelow chain id links

fixtureOperations :: Fixtures -> [Operation]
fixtureOperations f =
    concat
        [ [DescribeOwnGrant, InspectDescendants, RevokeDescendants, ReadArticlesIn (WholeCollection collection), AddArticle collection, DeleteCollection collection]
            ++ concat
                [ [ReadArticlesIn (OneArticle collection article), RenameArticle collection article, TagArticle collection article, ChangeArticleReadState collection article, DeleteArticle collection article]
                | article <- [articleA f, articleB f]
                ]
        | collection <- [collectionA f, collectionB f]
        ]

management :: NonEmpty GrantSnapshot -> [Operation]
management path = [operation (grantId (NonEmpty.head path)) (NonEmpty.toList path) | operation <- [InspectLink, RevokeLink]]

actorPath :: Fixtures -> Permissions -> Scope -> NonEmpty GrantSnapshot
actorPath f rights scope = (childOf (actorId f) rights (at 100) (rootGrant f)){grantScope = scope} :| [rootGrant f]

inState :: Maybe OneTime -> NonEmpty GrantSnapshot -> NonEmpty GrantSnapshot
inState state (actor :| ancestors) = actor{grantOneTime = state} :| ancestors

withAdditions :: Maybe Natural -> NonEmpty GrantSnapshot -> NonEmpty GrantSnapshot
withAdditions additions (actor :| ancestors) = actor{grantAdditionsLeft = additions} :| ancestors

rootGrant :: Fixtures -> GrantSnapshot
rootGrant f = GrantSnapshot (rootId f) Nothing (WholeCollection (collectionA f)) allPermissions Nothing 0 Nothing Nothing

childOf :: CapabilityId -> Permissions -> UTCTime -> GrantSnapshot -> GrantSnapshot
childOf identifier rights deadline parent = GrantSnapshot identifier (Just (grantId parent)) (grantScope parent) rights (Just deadline) (grantDepth parent + 1) Nothing Nothing

genTree :: Fixtures -> Gen (UTCTime, Tree GrantSnapshot)
genTree f = do
    instant <- at <$> chooseInteger (-1000000, 1000000)
    tree <- descend instant (rootGrant f) (subForest (identifiers f))
    pure (instant, tree)
  where
    descend instant parent branches = do
        count <- if Delegate `Set.member` grantPermissions parent && grantOneTime parent /= Just Unopened then chooseInt (0, length branches) else pure 0
        children <- forM (take count branches) $ \(Node identifier grandchildren) -> do
            rights <- Set.fromList <$> sublistOf [permission | permission <- Set.toList (grantPermissions parent), permission /= AddArticles || isNothing (grantAdditionsLeft parent)]
            scope <- case grantScope parent of
                WholeCollection collection -> elements [WholeCollection collection, OneArticle collection (articleA f), OneArticle collection (articleB f)]
                scope@(OneArticle _ _) -> pure scope

            let upper = maybe 1000000 (floor . (`diffUTCTime` instant)) (grantExpiresAt parent)
            seconds <- chooseInteger (1, upper)
            state <- elements [Nothing, Nothing, Just Opened, Just Unopened]
            additions <- if AddArticles `Set.member` rights then elements [Nothing, Nothing, Just 0, Just 1, Just 1000] else pure Nothing
            let child = (childOf identifier rights (addUTCTime (fromInteger seconds) instant) parent){grantScope = scope, grantOneTime = state, grantAdditionsLeft = additions}
            descend instant child grandchildren
        pure (Node parent children)

-- | A request with its lifetime in days and its limit of additions, whose permissions are often within those of the acting grant.
genRequest :: Fixtures -> GrantSnapshot -> Gen (Integer, Maybe Natural, LinkRequest)
genRequest f actor = do
    permissions <- Set.fromList <$> oneof [sublistOf (Set.toList (grantPermissions actor)), sublistOf (Set.toList allPermissions)]
    scope <- elements [LinkToCollection, LinkToArticle (articleA f), LinkToArticle (articleB f)]
    (days, lifetime) <- elements [(days, lifetime) | days <- [1 .. 20], Right lifetime <- [mkLifetime days]]
    oneTime <- elements [False, True]
    (additions, limit) <- elements ((Nothing, Nothing) : [(Just (fromInteger count), Just limit) | count <- [1, 2, 1000], Right limit <- [mkAdditionLimit count]])
    pure (days, additions, LinkRequest permissions scope lifetime Nothing oneTime limit)

-- | Whether a grant allows a link with the requested permissions and scope, without the production policy helpers.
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

standardTree :: Fixtures -> Tree GrantSnapshot
standardTree f = build Nothing 0 (identifiers f)
  where
    build parent depth (Node identifier children) =
        let deadline = if depth == 0 then Nothing else Just (at (100 - 10 * toInteger depth))
            grant = GrantSnapshot identifier parent (WholeCollection (collectionA f)) allPermissions deadline depth Nothing Nothing
         in Node grant (map (build (Just identifier) (depth + 1)) children)

treePaths :: Tree a -> [NonEmpty a]
treePaths (Node value children) = (value :| []) : [path <> (value :| []) | child <- children, path <- treePaths child]

subtrees :: Tree a -> [Tree a]
subtrees tree = tree : concatMap subtrees (subForest tree)

mirrored :: Tree a -> Tree a
mirrored (Node value children) = Node value (map mirrored (reverse children))

leftPath :: Tree a -> NonEmpty a
leftPath (Node value []) = value :| []
leftPath (Node value (child : _)) = NonEmpty.cons value (leftPath child)

changeAt :: Int -> (a -> a) -> [a] -> [a]
changeAt index change = zipWith (\position value -> if position == index then change value else value) [0 ..]

data Fixtures = Fixtures
    { collectionA :: CollectionId
    , collectionB :: CollectionId
    , articleA :: ArticleId
    , articleB :: ArticleId
    , rootId :: CapabilityId
    , actorId :: CapabilityId
    , childId :: CapabilityId
    , grandchildId :: CapabilityId
    , siblingId :: CapabilityId
    , otherRootId :: CapabilityId
    , identifiers :: Tree CapabilityId
    }

fixtures :: Either IdError Fixtures
fixtures =
    Fixtures
        <$> parseCollectionId "123e4567-e89b-42d3-a456-426614174100"
        <*> parseCollectionId "123e4567-e89b-42d3-a456-426614174101"
        <*> parseArticleId "123e4567-e89b-42d3-a456-426614174200"
        <*> parseArticleId "123e4567-e89b-42d3-a456-426614174201"
        <*> identifier 1
        <*> identifier 2
        <*> identifier 4
        <*> identifier 8
        <*> identifier 3
        <*> identifier 100
        <*> idTree 1
  where
    identifier :: Int -> Either IdError CapabilityId
    identifier number = parseCapabilityId ("123e4567-e89b-42d3-a456-" <> Text.justifyRight 12 '0' (Text.pack (show number)))
    idTree number = Node <$> identifier number <*> if number >= 16 then pure [] else traverse idTree [2 * number, 2 * number + 1]

allPermissions :: Permissions
allPermissions = Set.fromList [minBound .. maxBound]

now :: UTCTime
now = UTCTime (ModifiedJulianDay 60000) 0

at :: Integer -> UTCTime
at seconds = addUTCTime (fromInteger seconds) now

picosecond :: NominalDiffTime
picosecond = 1 / 1000000000000
