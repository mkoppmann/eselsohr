{- |
Module      : Grants
Description : Grants, paths, and trees for the tests of delegation and authorization

A path leads from a grant to the root, as the validation expects it, and 'deepestPath' has a grant at every depth.
'genTree' generates valid trees, in which each grant has some of what its parent can pass on.
-}
module Grants
    ( -- * Identifiers
      collectionA
    , collectionB
    , articleA
    , articleB
    , numbered

      -- * Grants
    , root
    , childOf
    , everyPermission

      -- * Paths and trees
    , depth1
    , depth2
    , depth3
    , depth4
    , deepestPath
    , genTree
    , treePaths

      -- * Times
    , now
    , at
    , picosecond
    ) where

import Assertions (valid)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (Day (..), NominalDiffTime, UTCTime (..), addUTCTime, diffUTCTime)
import Data.Tree (Tree (..))
import Eselsohr.Capability
import Eselsohr.Id
import Test.Tasty.QuickCheck (Gen, chooseInteger, elements, oneof, sublistOf)

------------------------------------------------------------------------
-- Identifiers
------------------------------------------------------------------------

collectionA, collectionB :: CollectionId
collectionA = valid (parseCollectionId "123e4567-e89b-42d3-a456-426614174100")
collectionB = valid (parseCollectionId "123e4567-e89b-42d3-a456-426614174101")

articleA, articleB :: ArticleId
articleA = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174200")
articleB = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174201")

-- | The root has the number 1, and the children of number n in 'genTree' have the numbers 2n and 2n + 1, up to 31.
numbered :: Int -> CapabilityId
numbered number = valid . parseCapabilityId $ "123e4567-e89b-42d3-a456-" <> Text.justifyRight 12 '0' (Text.show number)

------------------------------------------------------------------------
-- Grants
------------------------------------------------------------------------

root :: GrantSnapshot
root = GrantSnapshot (numbered 1) Nothing (WholeCollection collectionA) everyPermission Nothing 0 Nothing Nothing

-- | A child with the scope of its parent. It is valid if its parent can have one with these permissions and this deadline.
childOf :: GrantSnapshot -> CapabilityId -> Permissions -> UTCTime -> GrantSnapshot
childOf parent identifier permissions deadline = GrantSnapshot identifier (Just (grantId parent)) (grantScope parent) permissions (Just deadline) (grantDepth parent + 1) Nothing Nothing

everyPermission :: Permissions
everyPermission = Set.fromList [minBound .. maxBound]

------------------------------------------------------------------------
-- Paths and trees
------------------------------------------------------------------------

-- | The grants of 'deepestPath' below the root, each of which has every permission and ends ten seconds before its parent.
depth1, depth2, depth3, depth4 :: GrantSnapshot
depth1 = childOf root (numbered 2) everyPermission (at 90)
depth2 = childOf depth1 (numbered 4) everyPermission (at 80)
depth3 = childOf depth2 (numbered 8) everyPermission (at 70)
depth4 = childOf depth3 (numbered 16) everyPermission (at 60)

deepestPath :: NonEmpty GrantSnapshot
deepestPath = depth4 :| [depth3, depth2, depth1, root]

-- | A tree with up to five levels, and a time at which none of its grants has expired. The last one expires at most a million seconds later.
genTree :: Gen (UTCTime, Tree GrantSnapshot)
genTree = do
    instant <- at <$> chooseInteger (-1000000, 1000000)
    (instant,) <$> genBranches instant 1 root

genBranches :: UTCTime -> Int -> GrantSnapshot -> Gen (Tree GrantSnapshot)
genBranches instant number parent = do
    count <- if mayHaveChildren then elements (if parent == root then [1, 2] else [0, 1, 2, 2, 2]) else pure 0
    Node parent <$> traverse branch (take count [2 * number, 2 * number + 1])
  where
    mayHaveChildren = grantDepth parent < 4 && Delegate `Set.member` grantPermissions parent && grantOneTime parent /= Just Unopened
    branch child = genChild instant (numbered child) parent >>= genBranches instant child

genChild :: UTCTime -> CapabilityId -> GrantSnapshot -> Gen GrantSnapshot
genChild instant identifier parent = do
    -- Half of the children get as many permissions as possible, because few deep grants could do anything otherwise.
    permissions <- Set.fromList <$> oneof [pure inheritable, sublistOf inheritable]
    scope <- case grantScope parent of
        WholeCollection collection -> elements [WholeCollection collection, OneArticle collection articleA, OneArticle collection articleB]
        OneArticle collection article -> pure (OneArticle collection article)
    seconds <- chooseInteger (1, maybe 1000000 (floor . (`diffUTCTime` instant)) (grantExpiresAt parent))
    state <- elements [Nothing, Nothing, Nothing, Just Opened, Just Opened, Just Unopened]
    additions <- if AddArticles `Set.member` permissions then elements [Nothing, Nothing, Just 0, Just 1, Just 1000] else pure Nothing
    pure (childOf parent identifier permissions (addUTCTime (fromInteger seconds) instant)){grantScope = scope, grantOneTime = state, grantAdditionsLeft = additions}
  where
    inheritable = filter (\permission -> permission /= AddArticles || isNothing (grantAdditionsLeft parent)) (Set.toList (grantPermissions parent))

-- | The path of every grant in a tree.
treePaths :: Tree a -> [NonEmpty a]
treePaths = go []
  where
    go above (Node value children) = (value :| above) : concatMap (go (value : above)) children

------------------------------------------------------------------------
-- Times
------------------------------------------------------------------------

now :: UTCTime
now = UTCTime (ModifiedJulianDay 60000) 0

at :: Integer -> UTCTime
at seconds = addUTCTime (fromInteger seconds) now

picosecond :: NominalDiffTime
picosecond = 1 / 1000000000000
