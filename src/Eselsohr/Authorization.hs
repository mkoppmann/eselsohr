{- |
Module      : Eselsohr.Authorization
Description : Operation policy for grants and their targets

'decide' revalidates the acting grant chain at the supplied time and checks the permissions and scope that an t'Operation' requires.
Describing the acting grant to its holder requires no permission.
An unopened grant can only describe and open itself, whatever it holds, and no other grant can open it.
A grant with limited additions may add an article even if none is left, so whoever stores it has to check the number.
Links below the acting grant can be inspected and revoked even after they have expired, but only if their chain is valid otherwise and contains exactly the one of the acting grant.
'InspectDescendants' and 'RevokeDescendants' ask whether the acting grant can do this with any link at all, which a caller has to know before it looks for one.
-}
module Eselsohr.Authorization
    ( Operation (..)
    , PolicyError (..)
    , decide
    , inspectBelow
    ) where

import Control.Monad (void)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time (UTCTime)
import Data.Tree (Tree (..))
import Eselsohr.Capability
import Eselsohr.Id (ArticleId, CapabilityId, CollectionId)

data Operation
    = DescribeOwnGrant
    | OpenOwnGrant
    | ReadArticlesIn Scope
    | AddArticle CollectionId
    | RenameArticle CollectionId ArticleId
    | TagArticle CollectionId ArticleId
    | ChangeArticleReadState CollectionId ArticleId
    | DeleteArticle CollectionId ArticleId
    | IssueChild GrantSnapshot
    | InspectDescendants
    | RevokeDescendants
    | InspectLink CapabilityId [GrantSnapshot]
    | RevokeLink CapabilityId [GrantSnapshot]
    | DeleteCollection CollectionId
    deriving stock (Eq, Show)

data PolicyError
    = ActorChainRejected ChainError
    | ChildChainRejected ChainError
    | TargetChainRejected ChainError
    | OperationDenied
    deriving stock (Eq, Show)

decide :: UTCTime -> ValidChain -> Operation -> Either PolicyError ()
decide instant chain operation = do
    _ <- first ActorChainRejected $ validateChain instant collection (grantId actor) grants
    allow (not (isUnopened actor) || operation `elem` [DescribeOwnGrant, OpenOwnGrant])

    case operation of
        DescribeOwnGrant -> Right ()
        OpenOwnGrant -> allow (isUnopened actor)
        ReadArticlesIn scope -> require [ReadArticles] scope
        AddArticle target -> require [AddArticles] (WholeCollection target)
        RenameArticle target article -> require [ReadArticles, ChangeTitles] (OneArticle target article)
        TagArticle target article -> require [ReadArticles, ChangeTags] (OneArticle target article)
        ChangeArticleReadState target article -> require [ReadArticles, ChangeReadState] (OneArticle target article)
        DeleteArticle target article -> require [DeleteArticles] (OneArticle target article)
        IssueChild child -> do
            allow (has Delegate && grantOneTime child /= Just Opened)
            void . first ChildChainRejected $ validateChain instant collection (grantId child) (child : grants)
        InspectDescendants -> allow (InspectLinks `Set.member` effectivePermissions actor)
        RevokeDescendants -> allow (RevokeLinks `Set.member` effectivePermissions actor)
        InspectLink target path -> manage InspectLinks True target path
        RevokeLink target path -> manage RevokeLinks False target path
        DeleteCollection target -> allow (owner && target == collection)
  where
    grants = NonEmpty.toList (chainGrants chain)
    actor = NonEmpty.head (chainGrants chain)
    collection = scopeCollection (grantScope actor)
    owner = case grants of
        [_] -> True
        _ -> False
    has permission = permission `Set.member` grantPermissions actor
    require permissions scope = allow (all has permissions && scopeSubsetOf scope (grantScope actor))
    manage permission inspectRoot target path = do
        allow (has permission)
        checked <- first TargetChainRejected $ validateGrantStructure collection target path
        let (descendants, shared) = break ((== grantId actor) . grantId) (NonEmpty.toList checked)
        allow (shared == grants && (not (null descendants) || (inspectRoot && owner)))

{- | Arrange links as trees, each with those issued below it, if the acting grant may inspect every one of them.
Links with the same parent keep their order, and one that is not below the acting grant denies the whole result, so none is left out silently.
-}
inspectBelow :: forall link. ValidChain -> (link -> GrantSnapshot) -> [link] -> Either PolicyError [Tree link]
inspectBelow chain snapshot links = do
    decideNow InspectDescendants
    trees <- treesBelow (chainGrants chain)
    allow (sum (map length trees) == length links)
    pure trees
  where
    decideNow = decide (chainCheckedAt chain) chain
    children = Map.fromListWith (<>) [(grantParentId (snapshot link), [link]) | link <- reverse links]

    treesBelow :: NonEmpty GrantSnapshot -> Either PolicyError [Tree link]
    treesBelow path = traverse (tree path) (Map.findWithDefault [] (Just (grantId (NonEmpty.head path))) children)

    -- The decision about a link comes before its children, because it also rejects cycles and paths that are too long.
    tree path link = do
        let extended = NonEmpty.cons (snapshot link) path
        decideNow (InspectLink (grantId (snapshot link)) (NonEmpty.toList extended))
        Node link <$> treesBelow extended

allow :: Bool -> Either PolicyError ()
allow True = Right ()
allow False = Left OperationDenied
