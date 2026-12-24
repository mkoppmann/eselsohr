{- |
Module      : Eselsohr.Web.Handler
Description : Application functions behind the web routes

'showPage' gathers what the page of the bound bearer needs: the description of its grant and, when the grant has ReadArticles, the articles of the grant's scope.
It receives only the capabilities to describe the grant and to read articles, so it performs no other IO and cannot change articles; the web entry passes it the ones bound to the presented bearer.

A denial from either call makes the outcome 'PageDenied', so an expired, revoked, or unknown bearer looks like any invalid link.
A revocation between the two calls also ends in 'PageDenied'.

'submitArticle' validates a submitted URL and title and adds them, and 'submitTitle' validates a submitted title and changes it at the submitted revision.
Both first check with 'mayAddArticles' or 'mayChangeTitle' that the bound grant permits the submission, so a grant that doesn’t is denied for every input and never starts a write transaction.
This check grants nothing, because the protected operation authorizes the submission again.
When the input is invalid, or the edited article changed or no longer exists, they call 'showPage', so that the holder can correct the submission on the current page.
The outcome of an accepted addition is the same for a new and an already stored URL.
-}
module Eselsohr.Web.Handler
    ( PageOutcome (..)
    , showPage
    , SubmitOutcome (..)
    , submitArticle
    , TitleOutcome (..)
    , submitTitle
    ) where

import Bluefin.Eff (Eff, type (<:))
import Data.Set qualified as Set
import Data.Text (Text)
import Eselsohr.Article (Article, mkTitle)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Store
import Eselsohr.Web.Form (AddInput (..), TitleInput (..), TitleProblem (..), validateAdd)
import Eselsohr.Web.Page (mayAddArticles, mayChangeTitle)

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

-- | Whether the bound grant permits a submission, with the same denial for a grant that doesn’t and an unusable bearer.
checkGrant :: (e <: es) => GrantReader e -> (GrantView -> Bool) -> Eff es (Either ReadFailure ())
checkGrant grants permits = (>>= decide) <$> describeGrant grants
  where
    decide view = if permits view then Right () else Left ReadDenied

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
        Right () -> case validateAdd url title of
            Left problems -> SubmitRejected (AddInput url title problems) <$> showPage grants reader
            Right (validUrl, validTitle) -> either submitFailure (const Submitted) <$> addArticle writer validUrl validTitle

-- An addition fails only with a denial or a fault; the other edit failures cannot occur and count as faults.
submitFailure :: EditFailure -> SubmitOutcome
submitFailure = \case
    EditDenied -> SubmitDenied
    EditFault fault -> SubmitFault fault
    EditNotFound -> SubmitFault Unavailable
    EditConflict -> SubmitFault Unavailable
    EditInvalidRevision -> SubmitFault Unavailable
    EditRevisionExhausted -> SubmitFault Unavailable

data TitleOutcome
    = TitleChanged
    | -- | The edit was not applied; the page shows the current state of the holder’s articles.
      TitleRejected TitleProblem PageOutcome
    | TitleDenied
    | -- | The submitted revision is outside the range of stored revisions.
      TitleMalformed
    | TitleFault StoreFault

submitTitle :: (e1 <: es, e2 <: es, e3 <: es) => GrantReader e1 -> ArticleReader e2 -> ArticleWriter e3 -> TitleInput -> Eff es TitleOutcome
submitTitle grants reader writer (TitleInput identifier expected text) = do
    permitted <- checkGrant grants (`mayChangeTitle` identifier)
    case permitted of
        Left ReadDenied -> pure TitleDenied
        Left (ReadFault fault) -> pure (TitleFault fault)
        Right () -> case mkTitle text of
            Left _ -> TitleRejected TitleInvalid <$> showPage grants reader
            Right title -> changeTitle writer identifier title expected >>= either (titleFailure grants reader) (const (pure TitleChanged))

-- An article at the last revision can’t be edited until the operator repairs it, so exhaustion counts as a fault.
titleFailure :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleReader e2 -> EditFailure -> Eff es TitleOutcome
titleFailure grants reader = \case
    EditDenied -> pure TitleDenied
    EditNotFound -> TitleRejected TitleStale <$> showPage grants reader
    EditConflict -> TitleRejected TitleStale <$> showPage grants reader
    EditInvalidRevision -> pure TitleMalformed
    EditRevisionExhausted -> pure (TitleFault Unavailable)
    EditFault fault -> pure (TitleFault fault)
