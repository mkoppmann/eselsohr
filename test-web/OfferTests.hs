{- |
Module      : OfferTests
Description : Tests of what the pages offer the holder of a grant

For every set of permissions and both scopes, they compare the offers with the policy of the protected operations.
-}
module OfferTests (offerTests) where

import Assertions (gives, valid)
import Control.Monad (forM_)
import Data.Either (isRight)
import Data.List (subsequences)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Eselsohr.Authorization (Operation (..), decide)
import Eselsohr.Capability (GrantSnapshot (..), Permission (..), Scope (..), validateChain)
import Eselsohr.Id (ArticleId, CapabilityId, parseArticleId, parseCapabilityId)
import Eselsohr.Store (summarize)
import Eselsohr.Web.Offer
import RenderedPages (summaryAt)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, testCase)
import WebFixtures (day)

offerTests :: TestTree
offerTests =
    testGroup
        "Offers"
        [ testCase "a page offers what the policy permits" $
            forEveryGrant $ \grant permitted -> do
                let offers = summarize grant
                    about = [(mayAddArticles, AddArticle), (mayInspectLinks, InspectDescendants), (mayRevokeLinks, RevokeDescendants), (mayImportBookmarks, ImportArticles), (mayExportArticles, ReadArticlesIn WholeCollection)]
                    onArticle = [(mayChangeTitle, RenameArticle), (mayChangeTags, TagArticle), (mayChangeReadState, ChangeArticleReadState), (mayDeleteArticle, DeleteArticle)]
                assertEqual (show grant) [permitted operation | (_, operation) <- about] [offered offers | (offered, _) <- about]
                forM_ [article, otherArticle] $ \target ->
                    assertEqual (show grant) [permitted (operation target) | (_, operation) <- onArticle] [offered offers target | (offered, _) <- onArticle]
        , testCase "a link has a feed if the policy permits it to read the collection and nothing else" $
            forEveryGrant $ \grant permitted -> do
                let others = [AddArticle, IssueChild (childOf grant), InspectDescendants, RevokeDescendants, DeleteCollection] <> [operation article | operation <- [RenameArticle, TagArticle, ChangeArticleReadState, DeleteArticle]]
                assertEqual (show grant) (permitted (ReadArticlesIn WholeCollection) && not (any permitted others)) (hasFeed (summarize grant))
        , testCase "a holder may issue links if one of them could do something" $
            forEveryGrant $ \grant permitted -> do
                -- A grant with a limit can’t pass on AddArticles.
                let something = ReadArticlesIn (grantScope grant) : [AddArticle | isNothing (grantAdditionsLeft grant)] <> [operation article | operation <- [RenameArticle, TagArticle, ChangeArticleReadState, DeleteArticle]]
                assertEqual (show grant) (permitted (IssueChild (childOf grant)) && any permitted something) (mayIssueLinks (summarize grant))
        , testCase "a holder may create a link for a feed if the policy permits it to pass on reading the collection" $
            forEveryGrant $ \grant permitted ->
                assertEqual (show grant) (permitted (IssueChild (childOf grant){grantScope = WholeCollection, grantPermissions = Set.singleton ReadArticles})) (mayShareFeed (summarize grant))
        , testCase "a page has no form for links that could show nothing to do" $
            (\(depth, permissions, scope) -> mayShare (summaryAt depth (Set.fromList permissions) WholeCollection (Just (day 1))) scope)
                `gives` [ ((1, [ReadArticles, AddArticles], WholeCollection), False)
                        , ((4, [minBound .. maxBound], WholeCollection), False)
                        , ((1, [Delegate, InspectLinks, RevokeLinks], WholeCollection), False)
                        , ((1, [ChangeTitles, ChangeTags, ChangeReadState, DeleteArticles, Delegate], WholeCollection), False)
                        , ((1, [ChangeTitles, ChangeTags, ChangeReadState, DeleteArticles, Delegate], OneArticle article), True)
                        , ((1, [AddArticles, ChangeTitles, ChangeTags, Delegate], OneArticle article), False)
                        , ((1, [AddArticles, Delegate], WholeCollection), True)
                        ]
        ]

-- | A link below the grant that permits nothing.
childOf :: GrantSnapshot -> GrantSnapshot
childOf grant = GrantSnapshot linkId (Just (grantId grant)) (grantScope grant) Set.empty (Just (day 1)) 2 Nothing Nothing

-- | Each grant below the root, with whether the policy permits it an operation.
forEveryGrant :: (GrantSnapshot -> (Operation -> Bool) -> Assertion) -> Assertion
forEveryGrant check =
    forM_ [(permissions, scope, limit) | permissions <- map Set.fromList (subsequences [minBound .. maxBound]), scope <- [WholeCollection, OneArticle article], limit <- Nothing : [Just 3 | AddArticles `Set.member` permissions]] $ \(permissions, scope, limit) -> do
        let grant = GrantSnapshot heldId (Just rootId) scope permissions (Just (day 1)) 1 Nothing limit
            chain = valid (validateChain (day 0) (grant :| [root]))
        check grant (isRight . decide chain)
  where
    root = GrantSnapshot rootId Nothing WholeCollection (Set.fromList [minBound .. maxBound]) Nothing 0 Nothing Nothing

rootId, heldId, linkId :: CapabilityId
rootId = valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174004")
heldId = valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174005")
linkId = valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174006")

article, otherArticle :: ArticleId
article = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174002")
otherArticle = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174003")
