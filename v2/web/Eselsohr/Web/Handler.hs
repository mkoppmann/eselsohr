{- |
Module      : Eselsohr.Web.Handler
Description : Application functions behind the web routes

'showPage' gathers what the page of the bound bearer needs: the description of its grant and, when the grant has ReadArticles, the articles of the grant's scope.
It receives only the capabilities to describe the grant and to read articles, so it performs no other IO and cannot change articles; the web entry passes it the ones bound to the presented bearer.

A denial from either call makes the outcome 'PageDenied', so an expired, revoked, or unknown bearer looks like any invalid link.
A revocation between the two calls also ends in 'PageDenied'.

'submitArticle' validates a submitted URL and title and adds them, 'submitTitle' validates a submitted title and changes it at the submitted revision, and 'submitState' changes the read state in the same way.
'submitDeletion' deletes an article, and its outcome has no place for the contents of one.
Each first checks with 'mayAddArticles', 'mayChangeTitle', 'mayChangeReadState', or 'mayDeleteArticle' that the bound grant permits the submission, so a grant that doesn’t is denied for every input and never starts a write transaction.
This check grants nothing, because the protected operation authorizes the submission again.
When the input is invalid, the collection already contains the submitted URL, or the edited article changed or no longer exists, the first three call 'showPage', so that the holder can correct the submission on the current page.
The Store names an already stored URL only to a grant with ReadArticles, so the outcome of an addition through any other grant is the same for a new and a stored URL.
The outcome of a deletion is the same for a stored and a missing article.
-}
module Eselsohr.Web.Handler
    ( PageOutcome (..)
    , showPage
    , SubmitOutcome (..)
    , submitArticle
    , ChangeOutcome (..)
    , submitTitle
    , submitState
    , DeleteOutcome (..)
    , submitDeletion
    ) where

import Bluefin.Eff (Eff, type (<:))
import Data.Set qualified as Set
import Data.Text (Text)
import Eselsohr.Article (Article, mkTitle)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Id (ArticleId)
import Eselsohr.Store
import Eselsohr.Web.Form (AddInput (..), FieldProblem (..), RejectedEdit (..), StateInput (..), TitleInput (..), TitleProblem (..), validateAdd)
import Eselsohr.Web.Page (mayAddArticles, mayChangeReadState, mayChangeTitle, mayDeleteArticle)

data PageOutcome
    = PageShown GrantView (Maybe [Revised Article])
    | PageDenied
    | PageFault StoreFault

showPage :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleReader e2 -> Eff es PageOutcome
showPage grants reader = do
    described <- describeGrant grants
    case described of
        Left failure -> pure (readOutcome failure)
        Right view
            | ReadArticles `Set.member` viewPermissions view -> do
                listed <- listArticles reader (selectionFor (viewScope view))
                pure $ either readOutcome (PageShown view . Just) listed
            | otherwise -> pure (PageShown view Nothing)

-- | The articles a scope covers: the whole collection, or the one article.
selectionFor :: Scope -> ArticleSelection
selectionFor = \case
    WholeCollection _ -> AllArticles
    OneArticle _ identifier -> SingleArticle identifier

readOutcome :: ReadFailure -> PageOutcome
readOutcome = \case
    ReadDenied -> PageDenied
    ReadFault fault -> PageFault fault

-- | The description of the bound grant if it permits a submission, with the same denial for a grant that doesn’t and an unusable bearer.
checkGrant :: (e <: es) => GrantReader e -> (GrantView -> Bool) -> Eff es (Either ReadFailure GrantView)
checkGrant grants permits = (>>= decide) <$> describeGrant grants
  where
    decide view = if permits view then Right view else Left ReadDenied

data SubmitOutcome
    = Submitted
    | -- | The addition was not applied; the page belongs to a holder who may add.
      SubmitRejected AddInput PageOutcome
    | SubmitDenied
    | SubmitFault StoreFault

submitArticle :: (e1 <: es, e2 <: es, e3 <: es) => GrantReader e1 -> ArticleReader e2 -> ArticleWriter e3 -> Text -> Text -> Eff es SubmitOutcome
submitArticle grants reader writer url title = do
    permitted <- checkGrant grants mayAddArticles
    case permitted of
        Left ReadDenied -> pure SubmitDenied
        Left (ReadFault fault) -> pure (SubmitFault fault)
        Right _ -> case validateAdd url title of
            Left problems -> SubmitRejected (AddInput url title problems) <$> showPage grants reader
            Right (validUrl, validTitle) -> addArticle writer validUrl validTitle >>= addOutcome grants reader (AddInput url title [StoredUrl])

-- | The outcome of a protected addition, which rejects the given input if the Store says that the collection already contains its URL.
addOutcome :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleReader e2 -> AddInput -> Either EditFailure AddResult -> Eff es SubmitOutcome
addOutcome grants reader rejected = \case
    Right Accepted -> pure Submitted
    Right AlreadyStored -> SubmitRejected rejected <$> showPage grants reader
    Left failure -> pure (unrevisedFailure SubmitDenied SubmitFault failure)

-- | The outcome of a failed addition or deletion, which fails only with a denial or a fault; the other edit failures cannot occur and count as faults.
unrevisedFailure :: outcome -> (StoreFault -> outcome) -> EditFailure -> outcome
unrevisedFailure denied faulted = \case
    EditDenied -> denied
    EditFault fault -> faulted fault
    EditNotFound -> faulted Unavailable
    EditConflict -> faulted Unavailable
    EditInvalidRevision -> faulted Unavailable
    EditRevisionExhausted -> faulted Unavailable

-- | The result of a submitted title or read state.
data ChangeOutcome
    = Changed
    | -- | The edit was not applied; the page shows the current state of the holder’s articles.
      ChangeRejected RejectedEdit PageOutcome
    | ChangeDenied
    | -- | The submitted revision is outside the range of stored revisions.
      ChangeMalformed
    | ChangeFault StoreFault

submitTitle :: (e1 <: es, e2 <: es, e3 <: es) => GrantReader e1 -> ArticleReader e2 -> ArticleWriter e3 -> TitleInput -> Eff es ChangeOutcome
submitTitle grants reader writer input@(TitleInput identifier expected text) = do
    permitted <- checkGrant grants (`mayChangeTitle` identifier)
    case permitted of
        Left failure -> pure (changeRefused failure)
        Right _ -> case mkTitle text of
            Left _ -> ChangeRejected (RejectedTitle input TitleInvalid) <$> showPage grants reader
            Right title -> changeTitle writer identifier title expected >>= changeOutcome grants reader (RejectedTitle input TitleStale)

submitState :: (e1 <: es, e2 <: es, e3 <: es) => GrantReader e1 -> ArticleReader e2 -> ArticleWriter e3 -> StateInput -> Eff es ChangeOutcome
submitState grants reader writer (StateInput identifier expected state) = do
    permitted <- checkGrant grants (`mayChangeReadState` identifier)
    case permitted of
        Left failure -> pure (changeRefused failure)
        Right _ -> changeReadState writer identifier state expected >>= changeOutcome grants reader (StaleState identifier)

changeRefused :: ReadFailure -> ChangeOutcome
changeRefused = \case
    ReadDenied -> ChangeDenied
    ReadFault fault -> ChangeFault fault

{- | The outcome of a protected edit, which rejects the given stale edit if the article changed or no longer exists.
An article at the last revision can’t be edited until the operator repairs it, so exhaustion counts as a fault.
-}
changeOutcome :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleReader e2 -> RejectedEdit -> Either EditFailure (Revised Article) -> Eff es ChangeOutcome
changeOutcome grants reader stale = \case
    Right _ -> pure Changed
    Left EditDenied -> pure ChangeDenied
    Left EditNotFound -> ChangeRejected stale <$> showPage grants reader
    Left EditConflict -> ChangeRejected stale <$> showPage grants reader
    Left EditInvalidRevision -> pure ChangeMalformed
    Left EditRevisionExhausted -> pure (ChangeFault Unavailable)
    Left (EditFault fault) -> pure (ChangeFault fault)

data DeleteOutcome
    = -- | The article doesn’t exist anymore, and neither does the bound grant if this scope is the article.
      Deleted Scope
    | DeleteDenied
    | DeleteFault StoreFault

submitDeletion :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleWriter e2 -> ArticleId -> Eff es DeleteOutcome
submitDeletion grants writer identifier = do
    permitted <- checkGrant grants (`mayDeleteArticle` identifier)
    case permitted of
        Left ReadDenied -> pure DeleteDenied
        Left (ReadFault fault) -> pure (DeleteFault fault)
        Right view -> either (unrevisedFailure DeleteDenied DeleteFault) (const (Deleted (viewScope view))) <$> deleteArticle writer identifier
