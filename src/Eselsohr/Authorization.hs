{- |
Module      : Eselsohr.Authorization
Description : Operation policy for grants and their targets

'decide' checks the permissions and the scope that an t'Operation' requires, for the time at which the chain of the acting grant was checked.
It can’t notice that the chain is outdated, so each transaction has to check its own.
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
import Data.Foldable (toList)
import Data.List (isSuffixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Tree (Tree (..))
import Eselsohr.Capability
import Eselsohr.Id (ArticleId, CollectionId)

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
    | -- | The path from the link to the root.
      InspectLink (NonEmpty GrantSnapshot)
    | RevokeLink (NonEmpty GrantSnapshot)
    | DeleteCollection CollectionId
    deriving stock (Eq, Show)

data PolicyError
    = ChildChainRejected ChainError
    | TargetChainRejected ChainError
    | OperationDenied
    deriving stock (Eq, Show)

decide :: ValidChain -> Operation -> Either PolicyError ()
decide chain operation = case operation of
    DescribeOwnGrant -> Right ()
    OpenOwnGrant -> allow (isUnopened actor)
    _ | isUnopened actor -> Left OperationDenied
    ReadArticlesIn scope -> require [ReadArticles] scope
    AddArticle target -> require [AddArticles] (WholeCollection target)
    RenameArticle target article -> require [ReadArticles, ChangeTitles] (OneArticle target article)
    TagArticle target article -> require [ReadArticles, ChangeTags] (OneArticle target article)
    ChangeArticleReadState target article -> require [ReadArticles, ChangeReadState] (OneArticle target article)
    DeleteArticle target article -> require [DeleteArticles] (OneArticle target article)
    IssueChild child -> do
        allow (has Delegate && grantOneTime child /= Just Opened)
        void . first ChildChainRejected $ validateChain (chainCheckedAt chain) collection (NonEmpty.cons child path)
    InspectDescendants -> allow (InspectLinks `Set.member` effectivePermissions actor)
    RevokeDescendants -> allow (RevokeLinks `Set.member` effectivePermissions actor)
    InspectLink link -> manage InspectLinks link
    RevokeLink link -> manage RevokeLinks link
    DeleteCollection target -> allow (isNothing (grantParentId actor) && target == collection)
  where
    path@(actor :| _) = chainGrants chain
    collection = scopeCollection (grantScope actor)
    has permission = permission `Set.member` grantPermissions actor
    require permissions scope = allow (all has permissions && scopeSubsetOf scope (grantScope actor))
    manage permission link = do
        allow (has permission)
        first TargetChainRejected (validateGrantStructure collection link)
        allow (toList path `isSuffixOf` NonEmpty.tail link)

{- | Arrange links as trees, each with those issued below it, if the acting grant may inspect every one of them.
Links with the same parent keep their order, and one that is not below the acting grant denies the whole result, so none is left out silently.
-}
inspectBelow :: forall link. ValidChain -> (link -> GrantSnapshot) -> [link] -> Either PolicyError [Tree link]
inspectBelow chain snapshot links = do
    decide chain InspectDescendants
    trees <- treesBelow (chainGrants chain)
    allow (sum (map length trees) == length links)
    pure trees
  where
    children = Map.fromListWith (<>) [(grantParentId (snapshot link), [link]) | link <- reverse links]

    treesBelow :: NonEmpty GrantSnapshot -> Either PolicyError [Tree link]
    treesBelow path = traverse (tree path) (Map.findWithDefault [] (Just (grantId (NonEmpty.head path))) children)

    -- The decision about a link comes before its children, because it also rejects cycles and paths that are too long.
    tree path link = do
        let extended = NonEmpty.cons (snapshot link) path
        decide chain (InspectLink extended)
        Node link <$> treesBelow extended

allow :: Bool -> Either PolicyError ()
allow True = Right ()
allow False = Left OperationDenied
