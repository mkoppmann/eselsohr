{- |
Module      : EditFormTests
Description : Tests of the forms that edit an article, through the whole application

'sharedTests' run the common rules for the title, the tags, and the read state once for each t'EditForm'.
Every holder who may not edit an article must get the same response as with an invalid link.
-}
module EditFormTests (editFormTests) where

import ArticleForms
import Control.Monad (forM_, (>=>))
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (Article (..))
import Eselsohr.Capability (Permission (..))
import Holders
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))
import WebFixtures
import Prelude hiding (until)

editFormTests :: TestTree
editFormTests = testGroup "Edit forms" (titleTests : tagsTests : stateTests : map sharedTests [titleForm, tagsForm, stateForm])

------------------------------------------------------------------------
-- Single forms
------------------------------------------------------------------------

titleTests :: TestTree
titleTests =
    testGroup
        "Title form"
        [ testCase "the owner changes a title with the listed form" . withOwner $ \owner -> do
            store owner [target]
            before <- openAt owner "?all"
            before `contains` ["action=\"/b/" <> bearerOf owner <> "/edit?all#" <> anchorOf (articleId target) <> "\""]
            assertForm before target "0" "Target"

            submit owner "edit" (edit target "0" "  New   title ") >>= assertRedirect ("/b/" <> bearerOf owner)
            after <- openAt owner "?all"
            assertForm after target "1" "New title"
            after `lacks` ["Target"]
        , testCase "a matching no-op succeeds and keeps the revision" . withOwner $ \owner -> do
            store owner [target]
            unchanged owner (submit owner "edit" (edit target "0" "Target") >>= assertStatus 303)
        , testCase "a stale edit is refused with the submitted title, which then replaces the shown one" . withOwner $ \owner -> do
            store owner [target, other]
            submit owner "edit" (edit target "0" "Second") >>= assertStatus 303

            unchanged owner $ do
                stale <- submit owner "edit" (edit target "0" "<b>Third</b>")
                assertStatus 409 stale
                assertProblems stale target ["This article changed after you opened the page"]
                assertForm stale target "1" "<b>Third</b>"
                stale `contains` [">Second</a>"]
                stale `lacks` ["<b>"]
            submit owner "edit" (edit target "1" "Third") >>= assertStatus 303
            page <- open owner
            assertForm page target "2" "Third"
        , testCase "a stale no-op is a conflict" . withOwner $ \owner -> do
            store owner [target]
            submit owner "edit" (edit target "0" "Second") >>= assertStatus 303
            unchanged owner (submit owner "edit" (edit target "0" "Second") >>= assertStatus 409)
        , testCase "an invalid title is rejected and keeps the submitted title and revision" . withOwner $ \owner -> do
            store owner [target, other]
            submit owner "edit" (edit target "0" "Second") >>= assertStatus 303

            unchanged owner $ do
                let long = "\"><script>" <> Text.replicate 500 "a"
                rejected <- submit owner "edit" (edit target "0" long)
                assertStatus 422 rejected
                assertProblems rejected target ["The title must contain text"]
                assertForm rejected target "0" long
                assertForm rejected other "0" "Other"
                rejected `lacks` ["<script"]

                empty <- submit owner "edit" (edit target "1" "")
                assertStatus 422 empty
                assertProblems empty target ["The title must contain text"]
                assertForm empty target "1" ""
        , testCase "an invalid title is rejected whatever its article and revision" . withOwner $ \owner -> do
            store owner [target]
            gone <- submit owner "edit" (edit missing "0" ("<script>" <> Text.replicate 500 "a"))
            assertStatus 422 gone
            gone `contains` ["The article you edited no longer exists."]
            gone `lacks` ["script"]
            submit owner "edit" (edit target "9223372036854775808" "") >>= assertStatus 422
        , testCase "a link that can’t add any more articles still changes titles, and rejects invalid ones" . withOwner $ \owner -> do
            store owner [target]
            editor <- addLink owner (permitting [ReadArticles, AddArticles, ChangeTitles]){additionsLeft = Just 0}
            rejected <- submit editor "edit" (edit target "0" "")
            assertStatus 422 rejected
            assertProblems rejected target ["The title must contain text"]
            submit editor "edit" (edit target "0" "Second") >>= assertStatus 303
            page <- open owner
            assertForm page target "1" "Second"
        , testCase "an invalid title is denied, or the server is busy, if the page with it can’t be shown" . withOwner $ \owner -> do
            store owner [target]
            holder <- addLink owner (permitting [ReadArticles, ChangeTitles]){until = day 3}
            -- The description samples the clock first, and both reads of the page follow.
            forM_ [1, 2] $ \samples -> do
                clock <- clockWithSamples samples (day 2) (day 3)
                submit (holder `withClock` clock) "edit" (edit target "0" "") >>= assertDenied
            holdAfterFirstTransaction (collectionOf owner) (hostOf owner) (\held -> submit owner{hostOf = held} "edit" (edit target "0" "")) >>= assertBusy
        ]

tagsTests :: TestTree
tagsTests =
    testGroup
        "Tags in the form for the title"
        [ testCase "a form changes the tags, and an empty field removes them" . withOwner $ \owner -> do
            store owner [target, other]
            forM_
                [ ("0", "Haskell,  <b>\"&,haskell", "1", ["<b>\"&", "haskell"])
                , ("1", "haskell, <B>\"&", "1", ["<b>\"&", "haskell"])
                , ("1", "Über", "2", ["über"])
                , ("2", " , ", "3", [])
                ]
                $ \(revision, submitted, resulting, tags) -> do
                    submit owner "edit" (editTags target revision submitted) >>= assertStatus 303
                    page <- open owner
                    assertForm page target resulting "Target"
                    shownTags page @?= tags
                    editField "tags" page target @?= Just (Text.intercalate ", " tags)
        , testCase "a form can change the title and the tags at one revision" . withOwner $ \owner -> do
            store owner [target]
            submit owner "edit" (editBoth target "0" "New" "tag") >>= assertStatus 303
            page <- open owner
            assertForm page target "1" "New"
            shownTags page @?= ["tag"]
        , testCase "a holder with one permission sees and changes only the title or the tags, and an edit of both is denied" . withOwner $ \owner -> do
            store owner [tagged "stored" target]
            editor <- addLink owner (permitting [ReadArticles, ChangeTitles])
            tagger <- addLink owner (permitting [ReadArticles, ChangeTags])

            let fieldsOn page = filter (/= "edition") (map fst (fieldsOf (formOf "edit" page target)))
            mapM open [owner, editor, tagger] >>= (@?= [["title", "tags"], ["title"], ["tags"]]) . map fieldsOn
            unchanged owner . forM_ [(holder, title, tags) | holder <- [editor, tagger], title <- ["Target", "New", ""], tags <- ["stored", "new", Text.replicate 51 "a"]] $ \(holder, title, tags) ->
                submit holder "edit" (editBoth target "0" title tags) >>= assertDenied

            submit editor "edit" (edit target "0" "New") >>= assertStatus 303
            submit tagger "edit" (editTags target "1" "new") >>= assertStatus 303
            rejected <- submit tagger "edit" (editTags target "1" "newer")
            assertStatus 409 rejected
            fieldsOn rejected @?= ["tags"]
            page <- open owner
            assertForm page target "2" "New"
            shownTags page @?= ["new"]
        , testCase "invalid tags are rejected and keep the submitted title, tags, and revision" . withOwner $ \owner -> do
            store owner [tagged "stored" target]
            unchanged owner $ do
                forM_ [Text.intercalate "," (map Text.show [1 .. 11 :: Int]), "good, " <> Text.replicate 51 "a", "good, a\1b", Text.replicate 4097 ","] $ \tags -> do
                    rejected <- submit owner "edit" (editBoth target "7" "Second" tags)
                    assertStatus 422 rejected
                    assertProblems rejected target ["Separate the tags by commas"]
                    assertForm rejected target "7" "Second"
                    -- A page contains no control characters.
                    editField "tags" rejected target @?= Just (Text.filter (/= '\1') tags)

                both <- submit owner "edit" (editBoth target "0" "" "\"><script>\0")
                assertStatus 422 both
                assertProblems both target ["The title must contain text", "Separate the tags by commas"]
                both `contains` ["value=\"&quot;&gt;&lt;script&gt;"]
        , testCase "stale tags are refused with the submitted ones, which then replace the shown ones" . withOwner $ \owner -> do
            store owner [target]
            submit owner "edit" (editTags target "0" "second") >>= assertStatus 303

            stale <- submit owner "edit" (editTags target "0" "Third")
            assertStatus 409 stale
            assertProblems stale target ["This article changed after you opened the page, so your edit was not saved."]
            shownTags stale @?= ["second"]
            assertForm stale target "1" "Target"
            editField "tags" stale target @?= Just "Third"
            submit owner "edit" (editTags target "1" "Third") >>= assertStatus 303
            open owner >>= (@?= ["third"]) . shownTags
        , testCase "an edit without a field, or with one of them repeated, is rejected" . withOwner $ \owner -> do
            store owner [target]
            unchanged owner . forM_ [[], ["title", "title"], ["tags", "tags"], ["title", "tags", "tags"], ["Title"]] $ \names ->
                submit owner "edit" (("edition", edition target "0") : map (,"new") names) >>= assertStatus 400
        , testCase "the longest title and tags within the limit of a body are validated" . withOwner $ \owner -> do
            store owner [target]
            let longest = Text.replicate 4096 "\x1F434"
            submit owner "edit" (editBoth target "0" longest longest) >>= assertStatus 422
        ]

stateTests :: TestTree
stateTests =
    testGroup
        "Read-state form"
        [ testCase "the owner marks an article read and unread with the listed form" . withOwner $ \owner -> do
            store owner [target, other]
            before <- open owner
            assertState before target "0" "read" "Mark as read"

            submit owner "state" (mark target "0" "read") >>= assertRedirect ("/b/" <> bearerOf owner)
            marked <- openAt owner "?all"
            assertState marked target "1" "unread" "Mark as unread"
            assertState marked other "0" "read" "Mark as read"

            submit owner "state" (mark target "1" "unread") >>= assertStatus 303
            after <- open owner
            assertState after target "2" "read" "Mark as read"
        , testCase "a matching no-op succeeds and keeps the revision" . withOwner $ \owner -> do
            store owner [target]
            unchanged owner (submit owner "state" (mark target "0" "unread") >>= assertStatus 303)
        , testCase "a stale edit is refused with the stored state and title, also if it would change nothing" . withOwner $ \owner -> do
            store owner [target, other]
            submit owner "edit" (edit target "0" "Second") >>= assertStatus 303
            unchanged owner . forM_ ["read", "unread"] $ \state -> do
                stale <- submit owner "state" (mark target "0" state)
                assertStatus 409 stale
                stale `contains` ["The article below changed after you opened the page, so your last change was not saved. It is now marked as unread."]
                assertForm stale target "1" "Second"
                assertState stale target "1" "read" "Mark as read"
        , testCase "an unknown read state is rejected" . withOwner $ \owner -> do
            store owner [target]
            unchanged owner . forM_ ["", "Read", "done"] $ \state ->
                submit owner "state" (mark target "0" state) >>= (@?= (state, 400)) . (state,) . exchangeStatus
        ]

------------------------------------------------------------------------
-- Rules of each form
------------------------------------------------------------------------

data EditForm = EditForm
    { formName :: String
    , formKind :: Text
    , formPermission :: Permission
    , formField :: Text
    -- ^ A field that the form of an unread article contains only for a holder with the permission.
    , formEdit :: Article -> Text -> [(Text, Text)]
    -- ^ An edit that changes any article of the tests, at this revision.
    , formEdited :: Exchange -> Article -> Bool
    -- ^ Whether the page shows this edit.
    , formOtherEdits :: Article -> [[(Text, Text)]]
    -- ^ Edits of an unread article at revision zero that would not be applied or change nothing.
    }

titleForm, tagsForm, stateForm :: EditForm
titleForm =
    EditForm
        { formName = "title"
        , formKind = "edit"
        , formPermission = ChangeTitles
        , formField = "title"
        , formEdit = \edited revision -> edit edited revision "New"
        , formEdited = \page edited -> editField "title" page edited == Just "New"
        , formOtherEdits = \edited -> [edit edited "1" "New", edit edited "0" "", editBoth edited "0" "New" "new", editBoth edited "0" "New" (Text.replicate 51 "a")]
        }
tagsForm =
    EditForm
        { formName = "tags"
        , formKind = "edit"
        , formPermission = ChangeTags
        , formField = "tags"
        , formEdit = \edited revision -> editTags edited revision "New"
        , formEdited = \page edited -> editField "tags" page edited == Just "new"
        , formOtherEdits = \edited -> [editTags edited "1" "new", editTags edited "0" "", editTags edited "0" (Text.replicate 51 "a"), editBoth edited "0" "New" "new"]
        }
stateForm =
    EditForm
        { formName = "state"
        , formKind = "state"
        , formPermission = ChangeReadState
        , formField = "read"
        , formEdit = \edited revision -> mark edited revision "read"
        , formEdited = \page edited -> isJust (lookup "unread" (fieldsOf (formOf "state" page edited)))
        , formOtherEdits = \edited -> [mark edited "1" "read", mark edited "0" "unread"]
        }

sharedTests :: EditForm -> TestTree
sharedTests form =
    testGroup
        ("Rules of the form for the " <> formName form)
        [ testCase "method override and redirect fields are ignored" . withOwner $ \owner -> do
            store owner [target]
            send owner (formEdit form target "0" <> [("_method", "DELETE"), ("goto", "https://evil.example/")]) >>= assertRedirect ("/b/" <> bearerOf owner)
            assertEdited owner target
        , testCase "a holder without Read or the permission is denied for every edit" . withOwner $ \owner -> do
            store owner [target]
            blind <- addLink owner (permitting (allBut [ReadArticles]))
            reader <- addLink owner (permitting (allBut [formPermission form]))
            let offered holder = lookup (formField form) . (\page -> fieldsOf (formOf (formKind form) page target)) <$> open holder
            offered owner >>= assertBool "the owner gets no form" . isJust
            unchanged owner . forM_ [blind, reader] $ \holder -> do
                offered holder >>= (@?= Nothing)
                forM_ (formEdit form missing "0" : editsOf target) $ send holder >=> assertDenied
        , testCase "a holder of one article edits it and no other" . withOwner $ \owner -> do
            store owner [target, other]
            holder <- addLink owner (permitting [ReadArticles, formPermission form]){onlyFor = Just target}
            unchanged owner $ do
                forM_ (editsOf other <> editsOf missing) $ send holder >=> assertDenied
                stale <- send holder (formEdit form target "7")
                assertStatus 409 stale
                stale `lacks` ["Other"]

            before <- openAt owner "?all"
            send holder (formEdit form target "0") >>= assertStatus 303
            assertEdited owner target
            after <- openAt owner "?all"
            forM_ ["edit", "state"] $ \kind -> (length (formOf kind after other), formOf kind after other) @?= (1, formOf kind before other)
        , testCase "an edit reaches only the collection of its link" . withOwner $ \owner -> do
            neighbor <- anotherOwner owner
            store owner [target]
            store neighbor [article 1 "Second collection", article 2 "Foreign"]
            unchanged neighbor $ do
                send owner (formEdit form target "0") >>= assertStatus 303
                assertEdited owner target
                refused <- send owner (formEdit form (article 2 "Foreign") "0")
                assertStatus 409 refused
                refused `contains` ["The article you edited no longer exists."]
                refused `lacks` ["Foreign"]
        , testCase "malformed articles and revisions give 400, and a number of 19 digits that storage can’t represent gives 409" . withOwner $ \owner -> do
            store owner [target]
            reader <- addLink owner (permitting [ReadArticles])
            unchanged owner $ do
                forM_ [("", 400), ("-1", 400), ("1.0", 400), ("x", 400), ("99999999999999999999", 400), ("9223372036854775808", 409)] $ \(revision, status) -> do
                    response <- send owner (formEdit form target revision)
                    (revision, exchangeStatus response) @?= (revision, status)
                send owner (map (fmap (Text.replace (identifierOf target) "not-an-article")) (formEdit form target "0")) >>= assertStatus 400
                send reader (formEdit form target "9223372036854775808") >>= assertDenied
        , testCase "a busy collection asks to try again, and a corrupt one causes messages that only name the collection" . withOwner $ \unaware -> do
            (owner, logged) <- logging unaware
            store owner [target, other]
            exhaustRevision (collectionOf owner) (articleId other)
            unchanged owner . forM_ [holdExclusive, holdWriteLock] $ \hold -> hold (collectionOf owner) (send owner (formEdit form target "0")) >>= assertBusy
            logged >>= (@?= [])

            send owner (formEdit form other "9223372036854775807") >>= assertStatus 500
            -- No stored title has spaces around it.
            damage (collectionOf owner) "UPDATE article SET title = ' Target '"
            forM_ (editsOf target) $ send owner >=> assertStatus 500
            logged >>= (@?= replicate (1 + length (editsOf target)) (messageAbout owner "has corrupt data"))
        , testCase "a denied edit gets the same response beside a writer or a corrupt article" . withOwner $ \owner -> do
            store owner [target, other]
            let editing = permitting [ReadArticles, formPermission form]
            blind <- addLink owner (permitting (allBut [ReadArticles]))
            reader <- addLink owner (permitting (allBut [formPermission form]))
            outside <- addLink owner (permitting everything){onlyFor = Just other}
            expired <- addLink owner editing{until = day 1}
            revoked <- addLink owner editing
            removeLink revoked
            unknown <- stranger owner

            let denied = forM_ [(holder, fields) | holder <- [blind, reader, outside, expired, revoked, unknown], fields <- editsOf target] $ \(holder, fields) -> send holder fields >>= assertDenied
            unchanged owner denied
            holdWriteLock (collectionOf owner) denied
            corruptArticle (collectionOf owner) (identifierOf missing) (day 3)
            denied
        , testCase "a link that expires during its edit is denied" . withOwner $ \owner -> do
            store owner [target]
            holder <- addLink owner (permitting [ReadArticles, formPermission form]){until = day 3}
            -- Each transaction samples the clock once: the description, the edit, and after a conflict both reads of the page.
            unchanged owner . forM_ [("0", 1), ("7", 1), ("7", 2), ("7", 3)] $ \(revision, samples) -> do
                clock <- clockWithSamples samples (day 2) (day 3)
                send (holder `withClock` clock) (formEdit form target revision) >>= assertDenied
        ]
  where
    send holder = submit holder (formKind form)
    editsOf edited = formEdit form edited "0" : formOtherEdits form edited
    assertEdited :: Holder -> Article -> Assertion
    assertEdited owner edited = do
        page <- openAt owner "?all"
        assertBool "the page doesn’t show the edit" (formEdited form page edited)
        lookup "edition" (fieldsOf (formOf "edit" page edited)) @?= Just (edition edited "1")
        map snd (fieldsOf (formOf "state" page edited)) @?= [edition edited "1"]

target, other, missing :: Article
target = article 1 "Target"
other = article 2 "Other"
missing = article 9 "Missing"
