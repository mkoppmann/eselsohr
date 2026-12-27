{- |
Module      : RouteTests
Description : Tests for the route table and the fixed pages

A generated property compares 'route' with an independently written description of the table.
"StyleTests" compares the stylesheet of the fixed pages with the policy.
-}
module RouteTests (routeTests) where

import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Maybe (isJust)
import Data.Text (Text)
import Eselsohr.Web.FixedPage (FixedPage (..), renderFixedPage)
import Eselsohr.Web.Route
import Network.HTTP.Types (Method)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, checkCoverage, choose, cover, elements, forAll, frequency, oneof, testProperty, vectorOf, (===))

routeTests :: TestTree
routeTests = testGroup "Routes" [tableTests, pageTests]

tableTests :: TestTree
tableTests =
    testGroup
        "Route table"
        [ testCase "bearer page" $ do
            route "GET" ["b", "token"] @?= Just (BearerPage "token")
            route "HEAD" ["b", "token"] @?= Just (BearerPage "token")
            route "POST" ["b", "token"] @?= Nothing
        , testCase "actions" $ do
            route "POST" ["b", "token", "add"] @?= Just (BearerAction "token" AddArticle)
            route "POST" ["b", "token", "edit"] @?= Just (BearerAction "token" EditArticle)
            route "POST" ["b", "token", "state"] @?= Just (BearerAction "token" ChangeReadState)
            route "POST" ["b", "token", "delete"] @?= Just (BearerAction "token" DeleteArticle)
            route "POST" ["b", "token", "link"] @?= Just (BearerAction "token" IssueLink)
            route "POST" ["b", "token", "links"] @?= Just (BearerAction "token" RevokeLink)
            route "POST" ["b", "token", "delete-collection"] @?= Just (BearerAction "token" DeleteCollection)
            route "POST" ["b", "token", "open"] @?= Just (BearerAction "token" OpenLink)
        , testCase "only POST submits to an action, and GET and HEAD show a page" . forM_ [("add", BearerPage), ("edit", BearerPage), ("state", BearerPage), ("delete", BearerPage), ("link", SharePage), ("links", LinksPage), ("delete-collection", DeletionPage), ("open", BearerPage)] $ \(verb, page) -> do
            mapM_ (\method -> route method ["b", "token", verb] @?= Just (page "token")) ["GET", "HEAD"]
            mapM_ (\method -> route method ["b", "token", verb] @?= Nothing) ["PUT", "DELETE", "PATCH", "post", "get"]
        , testCase "deletion notices" . forM_ [(["deleted"], DeletionNotice), (["deleted", "collection"], CollectionDeletionNotice)] $ \(path, notice) -> do
            mapM_ (\method -> route method path @?= Just notice) ["GET", "HEAD"]
            route "POST" path @?= Nothing
        , testCase "exact path forms" $
            mapM_
                (\segments -> route "GET" segments @?= Nothing)
                [[], [""], ["b"], ["b", "token", ""], ["b", "token", "add", ""], ["b", "token", "links", ""], ["deleted", ""], ["deleted", "article"], ["deleted", "collection", ""], ["B", "token"], ["b", "token", "page"]]
        , testCase "a trailing slash on an action" $
            mapM_ (\verb -> route "POST" ["b", "token", verb, ""] @?= Nothing) ["add", "edit", "state", "delete", "link", "links", "delete-collection", "open"]
        , testProperty "matches exactly the documented table" $
            checkCoverage . forAll requests $ \(method, segments) ->
                cover 5 (fst (documented method segments)) "matching" $
                    (isJust (route method segments), bearerOf (route method segments)) === documented method segments
        ]
  where
    bearerOf = \case
        Just (BearerPage bearer) -> Just bearer
        Just (SharePage bearer) -> Just bearer
        Just (LinksPage bearer) -> Just bearer
        Just (DeletionPage bearer) -> Just bearer
        Just (BearerAction bearer _) -> Just bearer
        _ -> Nothing

-- | The route table as the design states it, written without 'route'.
documented :: Method -> [Text] -> (Bool, Maybe Text)
documented method = \case
    ["b", bearer] | method `elem` ["GET", "HEAD"] -> (True, Just bearer)
    ["b", bearer, verb] | method `elem` ["GET", "HEAD", "POST"] && verb `elem` ["add", "edit", "state", "delete", "link", "links", "delete-collection", "open"] -> (True, Just bearer)
    ["deleted"] | method `elem` ["GET", "HEAD"] -> (True, Nothing)
    ["deleted", "collection"] | method `elem` ["GET", "HEAD"] -> (True, Nothing)
    _ -> (False, Nothing)

-- | Requests near the table, from shaped paths with varied segments, and random paths.
requests :: Gen (Method, [Text])
requests = (,) <$> method <*> frequency [(3, shaped), (1, noise)]
  where
    method = frequency [(3, elements ["GET", "HEAD", "POST"]), (1, elements ["PUT", "DELETE", "PATCH", "OPTIONS", "get", "post", ""])]
    shaped =
        oneof
            [ sequence [prefix, segment]
            , sequence [prefix, segment, verb]
            , sequence [elements ["deleted", "Deleted", "b"]]
            , sequence [prefix, segment, verb, segment]
            ]
    prefix = elements ["b", "b", "B", "deleted"]
    verb = elements ["add", "edit", "state", "delete", "link", "links", "delete-collection", "open", "Add", "page", ""]
    noise = choose (0, 4) >>= flip vectorOf segment
    segment = elements ["b", "add", "edit", "state", "delete", "link", "links", "delete-collection", "deleted", "collection", "", "token", "v2.a.b", "b/"]

pageTests :: TestTree
pageTests =
    testCase "fixed pages are complete documents without scripts" $
        mapM_
            ( \page -> do
                let html = LazyByteString.toStrict (renderFixedPage page)
                assertBool (show page <> " has a doctype") (Char8.pack "<!DOCTYPE HTML>" `ByteString.isPrefixOf` html)
                assertBool (show page <> " declares its language") (contains "<html lang=\"en\">" html)
                assertBool (show page <> " names the application") (contains "<header>Eselsohr</header>" html)
                assertBool (show page <> " declares UTF-8") (contains "<meta charset=\"utf-8\">" html)
                assertBool (show page <> " has no script") (not (contains "<script" html))
            )
            [minBound .. maxBound :: FixedPage]
  where
    contains needle = ByteString.isInfixOf (Char8.pack needle)
