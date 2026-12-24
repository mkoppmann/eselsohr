{- |
Module      : Eselsohr.Web.Handler
Description : Application functions behind the web routes

'showPage' gathers what the page of the bound bearer needs: the description of its grant and, when the grant has ReadArticles, the articles of the grant's scope.
Its type names only the grant and article read effects, so it performs no other IO and cannot change articles; the web entry runs it with effects bound to the presented bearer.

A denial from either call makes the outcome 'PageDenied', so an expired, revoked, or unknown bearer looks like any invalid link.
A revocation between the two calls also ends in 'PageDenied'.

'submitArticle' adds a validated URL and title through the bound article writer and needs only that effect.
Its outcome says only whether the submission was accepted, denied, or failed, the same for a new and an already stored URL.

'submitTitle' validates a submitted title and changes it at the submitted revision.
It first checks with 'mayChangeTitle' that the bound grant permits the edit, so a grant that doesn’t gets 'TitleDenied' for every title and never starts a write transaction.
This check grants nothing, because the protected title change authorizes the edit again.
When the title is invalid, or the article changed or no longer exists, 'submitTitle' calls 'showPage', so that the holder can correct the edit on the current page.
-}
module Eselsohr.Web.Handler
    ( PageOutcome (..)
    , showPage
    , SubmitOutcome (..)
    , submitArticle
    , TitleOutcome (..)
    , submitTitle
    ) where

import Data.Set qualified as Set
import Effectful (Eff, (:>))
import Eselsohr.Article (Article, Title, mkTitle)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Store
import Eselsohr.Web.Form (TitleInput (..), TitleProblem (..))
import Eselsohr.Web.Page (mayChangeTitle)
import Eselsohr.WebUrl (WebUrl)

data PageOutcome
    = PageShown GrantView (Maybe [Revised Article])
    | PageDenied
    | PageFault StoreFault

showPage :: (GrantReader :> es, ArticleReader :> es) => Eff es PageOutcome
showPage = do
    described <- describeGrant
    case described of
        Left failure -> pure (readOutcome failure)
        Right view
            | ReadArticles `Set.member` viewPermissions view -> do
                listed <- listArticles (selectionFor (viewScope view))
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

data SubmitOutcome = Submitted | SubmitDenied | SubmitFault StoreFault

submitArticle :: (ArticleWriter :> es) => WebUrl -> Title -> Eff es SubmitOutcome
submitArticle url title = either submitFailure (const Submitted) <$> addArticle url title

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

submitTitle :: (GrantReader :> es, ArticleReader :> es, ArticleWriter :> es) => TitleInput -> Eff es TitleOutcome
submitTitle (TitleInput identifier expected text) = do
    described <- describeGrant
    case described of
        Left ReadDenied -> pure TitleDenied
        Left (ReadFault fault) -> pure (TitleFault fault)
        Right view
            | not (mayChangeTitle view identifier) -> pure TitleDenied
            | otherwise -> case mkTitle text of
                Left _ -> TitleRejected TitleInvalid <$> showPage
                Right title -> changeTitle identifier title expected >>= either titleFailure (const (pure TitleChanged))

-- An article at the last revision can’t be edited until the operator repairs it, so exhaustion counts as a fault.
titleFailure :: (GrantReader :> es, ArticleReader :> es) => EditFailure -> Eff es TitleOutcome
titleFailure = \case
    EditDenied -> pure TitleDenied
    EditNotFound -> TitleRejected TitleStale <$> showPage
    EditConflict -> TitleRejected TitleStale <$> showPage
    EditInvalidRevision -> pure TitleMalformed
    EditRevisionExhausted -> pure (TitleFault Unavailable)
    EditFault fault -> pure (TitleFault fault)
