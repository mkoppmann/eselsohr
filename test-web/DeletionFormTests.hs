{- |
Module      : DeletionFormTests
Description : Tests of the form that deletes an article, through the whole application

Every holder who may not delete an article must get the same response as with an invalid link, and one who can’t read must not learn whether it existed.
-}
module DeletionFormTests (deletionFormTests) where

import ArticleForms
import Control.Monad (forM_, (>=>))
import Eselsohr.Article (Article)
import Eselsohr.Capability (Permission (..))
import Holders
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import WebFixtures
import Prelude hiding (until)

deletionFormTests :: TestTree
deletionFormTests =
    testGroup
        "Deletion form"
        [ testCase "the owner deletes an article with the listed form, and again without a difference" . withOwner $ \owner -> do
            store owner [target, other]
            before <- openAt owner "?all"
            fieldsOf (formOf "delete" before target) @?= [("article", identifierOf target)]

            delete owner target >>= assertRedirect ("/b/" <> bearerOf owner)
            after <- openAt owner "?all"
            articleTitles after @?= ["Other"]
            forM_ ["edit", "state"] $ \kind -> (length (formOf kind after other), formOf kind after other) @?= (1, formOf kind before other)
            after `lacks` ["Target", "https://example.com/1", identifierOf target]
            unchanged owner (delete owner target >>= assertRedirect ("/b/" <> bearerOf owner))
        , testCase "a holder of one article ends at the deletion notice, and its link no longer works" . forM_ [[DeleteArticles], [ReadArticles, DeleteArticles]] $ \chosen -> withOwner $ \unaware -> do
            (owner, logged) <- logging unaware
            store owner [target, other]
            holder <- addLink owner (permitting chosen){onlyFor = Just target}
            page <- open holder
            fieldsOf (formOf "delete" page target) @?= [("article", identifierOf target)]

            delete holder target >>= assertRedirect "/deleted"
            logged >>= (@?= [])
            open holder >>= assertDenied
            delete holder target >>= assertDenied
            open owner >>= (@?= ["Other"]) . articleTitles
        , testCase "a holder without Read can’t tell a stored article from a missing one" . withOwner $ \owner -> do
            store owner [target]
            holder <- addLink owner (permitting [DeleteArticles])
            open holder >>= (`lacks` ["<form", "Target", "example.com"])
            absent <- unchanged owner (delete holder missing)
            assertRedirect ("/b/" <> bearerOf holder) absent
            delete holder target >>= assertSameResponse absent
            openAt owner "?all" >>= (`contains` ["No articles yet."])
        , testCase "a deletion ends the links limited to its article and no others" . withOwner $ \owner -> do
            store owner [target, other]
            readers <- mapM (addLink owner) [(permitting [ReadArticles]){onlyFor = scope} | scope <- [Just target, Just other, Nothing]]
            delete owner target >>= assertStatus 303
            mapM open readers >>= (@?= [404, 200, 200]) . map exchangeStatus
        , testCase "method override and redirect fields are ignored" . withOwner $ \owner -> do
            store owner [target]
            submit owner "delete" [("article", identifierOf target), ("_method", "GET"), ("goto", "https://evil.example/")] >>= assertRedirect ("/b/" <> bearerOf owner)
            openAt owner "?all" >>= (`contains` ["No articles yet."])
        , testCase "a deletion reaches only the collection of its link" . withOwner $ \owner -> do
            neighbor <- anotherOwner owner
            store owner [target]
            store neighbor [target, other]
            unchanged neighbor $ do
                absent <- unchanged owner (delete owner other)
                delete owner target >>= assertSameResponse absent
            openAt owner "?all" >>= (`contains` ["No articles yet."])
        , testCase "a holder who may not delete the article is denied, also beside a writer or a corrupt article" . withOwner $ \owner -> do
            store owner [target, other]
            keeper <- addLink owner (permitting (allBut [DeleteArticles]))
            outside <- addLink owner (permitting everything){onlyFor = Just other}
            expired <- addLink owner (permitting everything){until = day 1}
            revoked <- addLink owner (permitting everything)
            removeLink revoked
            unknown <- stranger owner

            open keeper >>= (`lacks` [bearerOf keeper <> "/delete"])
            let denied = forM_ [keeper, outside, expired, revoked, unknown] $ \holder -> forM_ [target, missing] $ delete holder >=> assertDenied
            unchanged owner denied
            holdWriteLock (collectionOf owner) denied
            corruptArticle (collectionOf owner) (identifierOf missing) (day 3)
            denied
        , testCase "a malformed article is rejected" . withOwner $ \owner -> do
            store owner [target]
            unchanged owner . forM_ [[], [("article", "")], [("article", "not-an-article")]] $ submit owner "delete" >=> assertStatus 400
        , testCase "a busy collection asks to try again, and a corrupt one causes a message that only names the collection" . withOwner $ \unaware -> do
            (owner, logged) <- logging unaware
            store owner [target]
            unchanged owner . forM_ [holdExclusive, holdWriteLock] $ \hold -> hold (collectionOf owner) (delete owner target) >>= assertBusy
            logged >>= (@?= [])
            damage (collectionOf owner) "DELETE FROM collection_meta"
            delete owner target >>= assertStatus 500
            logged >>= (@?= [messageAbout owner "has corrupt data"])
        , testCase "a deletion that can’t be written fails, but one of a missing article has nothing to write" . withOwner $ \owner -> do
            store owner [target]
            damage (collectionOf owner) "CREATE TRIGGER reject_deletion BEFORE DELETE ON article BEGIN SELECT RAISE(ABORT, 'rejected'); END"
            unchanged owner $ do
                delete owner target >>= assertStatus 500
                delete owner missing >>= assertStatus 303
        , testCase "a link that expires during its deletion is denied" . withOwner $ \owner -> do
            store owner [target]
            holder <- addLink owner (permitting [DeleteArticles]){onlyFor = Just target, until = day 3}
            -- The description samples the clock first, and the deletion follows.
            clock <- clockWithSamples 1 (day 2) (day 3)
            unchanged owner (delete (holder `withClock` clock) target >>= assertDenied)
        ]
  where
    delete holder deleted = submit holder "delete" [("article", identifierOf deleted)]

target, other, missing :: Article
target = article 1 "Target"
other = article 2 "Other"
missing = article 9 "Missing"
