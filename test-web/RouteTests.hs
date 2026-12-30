{- |
Module      : RouteTests
Description : Tests of the route table

They compare it with a second one, which lists every combination of a method and a path that leads somewhere.
-}
module RouteTests (routeTests) where

import Control.Monad (replicateM)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Eselsohr.Web.Route
import Network.HTTP.Types (Method)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (testCase, (@?=))

routeTests :: TestTree
routeTests =
    testCase "each documented method and path leads to its page or action, and no other does" $
        [(method, path, found) | method <- methods, path <- paths, let found = route method path, found /= Map.lookup (method, path) documented] @?= []
  where
    methods = ["GET", "HEAD", "POST", "PUT", "DELETE", "PATCH", "OPTIONS", "get", "post", ""]
    paths = concatMap (`replicateM` segments) [0 .. 3] <> [path <> [end] | path <- replicateM 3 segments, end <- ["", "add"]] <> map snd (Map.keys documented)

-- | What each segment of a path can be. The second one of a bearer’s page can be any of them.
segments :: [Text]
segments = ["b", "B", "token", "add", "edit", "state", "delete", "link", "links", "delete-collection", "open", "feed", "import", "export", "deleted", "collection", "article", "Add", "Deleted", "page", "b/", ""]

documented :: Map (Method, [Text]) Route
documented =
    Map.fromList $
        [((method, path), page) | method <- ["GET", "HEAD"], (path, page) <- public <> concatMap pages segments]
            <> [(("POST", ["b", bearer, verb]), BearerAction bearer action) | bearer <- segments, (verb, action, _) <- actions]
  where
    public = [([], Start), (["deleted"], DeletionNotice), (["deleted", "collection"], CollectionDeletionNotice)]
    pages bearer = (["b", bearer], BearerPage bearer) : (["b", bearer, "feed"], Feed bearer) : (["b", bearer, "export"], Export bearer) : [(["b", bearer, verb], page bearer) | (verb, _, page) <- actions]
    -- A form posts to its action, and the page at the same address appears if someone reloads the result.
    actions =
        [ ("add", AddArticle, BearerPage)
        , ("edit", EditArticle, BearerPage)
        , ("state", ChangeReadState, BearerPage)
        , ("delete", DeleteArticle, BearerPage)
        , ("open", OpenLink, BearerPage)
        , ("link", IssueLink, SharePage)
        , ("links", RevokeLink, LinksPage)
        , ("delete-collection", DeleteCollection, DeletionPage)
        , ("import", ImportBookmarks, ImportPage)
        ]
