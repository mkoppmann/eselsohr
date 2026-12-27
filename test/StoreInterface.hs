{- |
Module      : StoreInterface
Description : External consumer checks of the application-facing Store interface

This suite depends on the public library only, not on the private SQLite or runtime libraries, so it uses "Eselsohr.Store" as application code would.
'_titlesOf' and '_mayAdd' only need to compile, with no other capabilities than those in their types.
No test checks that the module exports no connection, opening function, SQL, data path, clock, or binding constructor.
-}
module StoreInterface (storeInterfaceTests) where

import Bluefin.Eff (Eff, type (<:))
import Data.Set qualified as Set
import Data.Time (UTCTime (..), fromGregorian)
import Eselsohr.Article (Article (..), Title, mkTitle, newArticle)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Id (parseArticleId)
import Eselsohr.Listing (Filter (..), Listing (..), unlimited)
import Eselsohr.Store
import Eselsohr.WebUrl (parseWebUrl)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

storeInterfaceTests :: TestTree
storeInterfaceTests =
    testGroup
        "Store interface"
        [ testCase "revisions stay outside article values" $ do
            article <- sampleArticle
            let stored = Revised article (Revision 3)
            assertBool "article value changed" (revisedValue stored == article)
            revision stored @?= Revision 3
        , testCase "failure values render without data" $ do
            map show [Denied, Fault Busy, Fault Corrupt, Fault Unavailable]
                @?= ["Denied", "Fault Busy", "Fault Corrupt", "Fault Unavailable"]
            map show [OperationFailed Denied, EditNotFound, EditConflict, EditInvalidRevision, EditRevisionExhausted]
                @?= ["OperationFailed Denied", "EditNotFound", "EditConflict", "EditInvalidRevision", "EditRevisionExhausted"]
        ]

_mayAdd :: (e <: es) => GrantReader e -> Eff es (Either Failure Bool)
_mayAdd grants = fmap allowed <$> describeGrant grants
  where
    allowed = \case
        UsableGrant (DescribedGrant _ grant) -> mayAdd grant
        UnopenedGrant _ -> False
    mayAdd grant = AddArticles `Set.member` summaryPermissions grant && isWhole (summaryScope grant)
    isWhole = \case
        WholeCollection _ -> True
        OneArticle _ _ -> False

_titlesOf :: (e <: es) => ArticleReader e -> Eff es (Either Failure [Title])
_titlesOf reader = fmap (map (articleTitle . revisedValue) . listingArticles) <$> listArticles reader (unlimited Everything 1) Nothing

sampleArticle :: IO Article
sampleArticle = either assertFailure pure $ do
    identifier <- describe (parseArticleId "123e4567-e89b-42d3-a456-426614174002")
    title <- describe (mkTitle "A title")
    url <- describe (parseWebUrl "https://example.com/")
    pure (newArticle identifier title url (UTCTime (fromGregorian 2026 10 4) 0))
  where
    describe :: (Show e) => Either e a -> Either String a
    describe = either (Left . show) Right
