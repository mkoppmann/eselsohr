{- |
Module      : Eselsohr.Web.Handler
Description : Application functions behind the web routes

'showPage' gathers the t'PageContent' for the bound bearer: the description of its grant and, when the grant has ReadArticles, the articles of the grant's scope.
It receives only the capabilities to describe the grant and to read articles, so it performs no other IO and cannot change articles; the web entry passes it the ones bound to the presented bearer.

'submitArticle' validates a submitted URL and title and adds them, 'submitTitle' validates a submitted title and changes it at the submitted revision, and 'submitState' changes the read state in the same way.
'submitDeletion' deletes an article, and its outcome has no place for the contents of one.
Each first checks with 'mayAddArticles', 'mayChangeTitle', 'mayChangeReadState', or 'mayDeleteArticle' that the bound grant permits the submission, so a grant that doesn’t is denied for every input and never starts a write transaction.
This check grants nothing, because the protected operation authorizes the submission again.
When the input is invalid, the collection is full or already contains the submitted URL, or the edited article changed or no longer exists, the first three call 'showPage', so that the holder can correct the submission on the current page.
The Store names an already stored URL only to a grant with ReadArticles, so the outcome of an addition through any other grant is the same for a new and a stored URL.
The outcome of a deletion is the same for a stored and a missing article.

A t'Failure' of a Store call ends each of them and is passed on, so a revocation between two calls is a denial too.
A missing permission gives the same denial as an expired, revoked, or unknown bearer, and an exhausted revision counts as a fault.
-}
module Eselsohr.Web.Handler
    ( PageContent (..)
    , showPage
    , SubmitOutcome (..)
    , submitArticle
    , ChangeOutcome (..)
    , submitTitle
    , submitState
    , submitDeletion
    ) where

import Bluefin.Eff (Eff, type (<:))
import Data.Set qualified as Set
import Data.Text (Text)
import Eselsohr.Article (Article, mkTitle)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Id (ArticleId)
import Eselsohr.Store
import Eselsohr.Web.Form (AddInput (..), AddProblem (..), RejectedEdit (..), StateInput (..), TitleInput (..), TitleProblem (..), validateAdd)
import Eselsohr.Web.Page (mayAddArticles, mayChangeReadState, mayChangeTitle, mayDeleteArticle)

-- | What the bound grant permits and, if it has ReadArticles, the articles of its scope.
data PageContent = PageContent GrantView (Maybe [Revised Article])

showPage :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleReader e2 -> Eff es (Either Failure PageContent)
showPage grants reader = do
    described <- describeGrant grants
    case described of
        Left failure -> pure (Left failure)
        Right view
            | ReadArticles `Set.member` viewPermissions view -> fmap (PageContent view . Just) <$> listArticles reader (selectionFor (viewScope view))
            | otherwise -> pure (Right (PageContent view Nothing))

-- | The articles a scope covers: the whole collection, or the one article.
selectionFor :: Scope -> ArticleSelection
selectionFor = \case
    WholeCollection _ -> AllArticles
    OneArticle _ identifier -> SingleArticle identifier

-- | Continue if the bound grant permits a submission, with the same denial for a grant that doesn’t and an unusable bearer.
whenPermitted :: (e <: es) => GrantReader e -> (GrantView -> Bool) -> (GrantView -> Eff es (Either Failure outcome)) -> Eff es (Either Failure outcome)
whenPermitted grants permits continue = do
    described <- describeGrant grants
    case described of
        Left failure -> pure (Left failure)
        Right view
            | permits view -> continue view
            | otherwise -> pure (Left Denied)

-- | The result of a submitted addition.
data SubmitOutcome
    = Submitted
    | -- | The addition was not applied; the page belongs to a holder who may add.
      SubmitRejected AddInput PageContent

submitArticle :: (e1 <: es, e2 <: es, e3 <: es) => GrantReader e1 -> ArticleReader e2 -> ArticleWriter e3 -> Text -> Text -> Eff es (Either Failure SubmitOutcome)
submitArticle grants reader writer url title =
    whenPermitted grants mayAddArticles $ \_ -> case validateAdd url title of
        Left problems -> reject problems
        Right (validUrl, validTitle) -> do
            added <- addArticle writer validUrl validTitle
            case added of
                Left failure -> pure (Left failure)
                Right Accepted -> pure (Right Submitted)
                Right AlreadyStored -> reject [StoredUrl]
                Right CollectionFull -> reject [FullCollection]
  where
    reject problems = fmap (SubmitRejected (AddInput url title problems)) <$> showPage grants reader

-- | The result of a submitted title or read state.
data ChangeOutcome
    = Changed
    | -- | The edit was not applied; the page shows the current state of the holder’s articles.
      ChangeRejected RejectedEdit PageContent
    | -- | The submitted revision is outside the range of stored revisions.
      ChangeMalformed

submitTitle :: (e1 <: es, e2 <: es, e3 <: es) => GrantReader e1 -> ArticleReader e2 -> ArticleWriter e3 -> TitleInput -> Eff es (Either Failure ChangeOutcome)
submitTitle grants reader writer input@(TitleInput identifier expected text) =
    whenPermitted grants (`mayChangeTitle` identifier) $ \_ -> case mkTitle text of
        Left _ -> rejectChange grants reader (RejectedTitle input TitleInvalid)
        Right title -> changeTitle writer identifier title expected >>= changeOutcome grants reader (RejectedTitle input TitleStale)

submitState :: (e1 <: es, e2 <: es, e3 <: es) => GrantReader e1 -> ArticleReader e2 -> ArticleWriter e3 -> StateInput -> Eff es (Either Failure ChangeOutcome)
submitState grants reader writer (StateInput identifier expected state) =
    whenPermitted grants (`mayChangeReadState` identifier) $ \_ ->
        changeReadState writer identifier state expected >>= changeOutcome grants reader (StaleState identifier)

{- | The outcome of a protected edit, which rejects the given stale edit if the article changed or no longer exists.
An article at the last revision can’t be edited until the operator repairs it, so exhaustion counts as a fault.
-}
changeOutcome :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleReader e2 -> RejectedEdit -> Either EditFailure (Revised Article) -> Eff es (Either Failure ChangeOutcome)
changeOutcome grants reader stale = \case
    Right _ -> pure (Right Changed)
    Left (OperationFailed failure) -> pure (Left failure)
    Left EditNotFound -> rejectChange grants reader stale
    Left EditConflict -> rejectChange grants reader stale
    Left EditInvalidRevision -> pure (Right ChangeMalformed)
    Left EditRevisionExhausted -> pure (Left (Fault Unavailable))

rejectChange :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleReader e2 -> RejectedEdit -> Eff es (Either Failure ChangeOutcome)
rejectChange grants reader rejected = fmap (ChangeRejected rejected) <$> showPage grants reader

-- | Delete an article and return the scope of the bound grant, which ended with the article if this is its scope.
submitDeletion :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleWriter e2 -> ArticleId -> Eff es (Either Failure Scope)
submitDeletion grants writer identifier =
    whenPermitted grants (`mayDeleteArticle` identifier) $ \view ->
        fmap (const (viewScope view)) <$> deleteArticle writer identifier
