{- |
Module      : Eselsohr.Web.Handler
Description : Application functions behind the web routes

'showPage' gathers the t'PageContent' for the bound bearer: the description of its grant and, when the grant has ReadArticles, its article or the page of the collection that a t'View' selects.
Only the grant decides which of them is read, so the view changes nothing for a grant limited to one article or without ReadArticles.
It receives only the capabilities to describe the grant and to read articles, so it performs no other IO and cannot change articles; the web entry passes it the ones bound to the presented bearer.

'showShared' gathers what the page with the forms for links needs, with the title of the article that these links are about if the grant may read it.
It never chooses the collection for an article that is gone or for a malformed identifier, and it shows the page of the bearer to a holder who can’t share anything.
'showLinks' gathers the list of the links below the bound grant, and shows the page of the bearer to a holder who may not see them.
'showDeletion' gathers the number of articles for the page on which the owner deletes the collection, and shows the page of the bearer to every other holder.

'submitArticle' validates a submitted URL and title and adds them.
With a t'PublicWeb', the title may be empty, and 'addWithFetchedTitle' adds the article with the one of its page or the host of its URL.
'submitEdit' validates a submitted title, tags, or both and changes them at the submitted revision, and 'submitState' changes the read state in the same way.
'submitDeletion' deletes an article, and its outcome has no place for the contents of one.
'submitLink' issues a link, and only its outcome contains the new bearer.
'submitRevocation' revokes a link, and its outcome is the same for a revoked and a missing one.
'submitCollectionDeletion' deletes the collection if the owner confirmed it, and otherwise calls 'showDeletion'.
Each first checks with 'mayAddArticles', 'mayChangeTitle', 'mayChangeTags', 'mayChangeReadState', 'mayDeleteArticle', 'mayIssueLinks', 'mayRevokeLinks', or 'mayDeleteCollection' that the bound grant permits the submission, so a grant that doesn’t is denied for every input and never starts a write transaction or a fetch.
An edit is only permitted if the grant may change everything that it names.
This check grants nothing, because the protected operation authorizes the submission again.
Only 'mayIssueLinks' denies more than this operation, namely links below one that can do nothing.
When the input is invalid, the collection is full or already contains the submitted URL, or the edited article changed or no longer exists, the first three call 'showPage', so that the holder can correct the submission on the current page.
The t'Focus' of this page is the edited article, so the holder sees it wherever it is now, or the submitted URL, whose article the message names.
The Store names an already stored URL only to a grant with ReadArticles, so the outcome of an addition through any other grant is the same for a new and a stored URL.
'submitLink' shows the page too, without a focus, if the article of the new link no longer exists or the collection has no place for the link, while a request beyond the bound grant is a denial.
The outcome of a deletion is the same for a stored and a missing article.

A t'Failure' of a Store call ends each of them and is passed on, so a revocation between two calls is a denial too.
A missing permission gives the same denial as an expired, revoked, or unknown bearer, and an exhausted revision counts as a fault.
-}
module Eselsohr.Web.Handler
    ( PageContent (..)
    , showPage
    , Reserved (..)
    , showShared
    , showLinks
    , showDeletion
    , SubmitOutcome (..)
    , submitArticle
    , ChangeOutcome (..)
    , submitEdit
    , submitState
    , submitDeletion
    , LinkOutcome (..)
    , submitLink
    , submitRevocation
    , DeletionOutcome (..)
    , submitCollectionDeletion
    ) where

import Bluefin.Eff (Eff, type (<:))
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Eselsohr.Article (Article (..))
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Fetch (PublicWeb)
import Eselsohr.Fetch.Addition (addWithFetchedTitle)
import Eselsohr.Id (ArticleId, CapabilityId)
import Eselsohr.Link (LinkName, LinkRequest (..), LinkScope (..))
import Eselsohr.Listing (Focus (..), Listing (..), Sizes (..), View)
import Eselsohr.Store
import Eselsohr.Web.Form (AddInput (..), AddProblem (..), EditField (..), EditInput (..), EditProblem (..), LinkProblem (..), RejectedEdit (..), StateInput (..), rejectedArticle, validateAdd, validateEdit)
import Eselsohr.Web.Offer
import Eselsohr.Web.Page (Readable (..))
import Eselsohr.Web.SharePage (Shared (..))

-- | What the bound grant permits, and what it lets its holder read.
data PageContent = PageContent DescribedGrant Readable

showPage :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleReader e2 -> View -> Maybe Focus -> Eff es (Either Failure PageContent)
showPage grants reader view focus = withGrant grants $ \own@(DescribedGrant _ grant) ->
    if ReadArticles `Set.notMember` viewPermissions grant
        then pure (Right (PageContent own NothingReadable))
        else
            fmap (PageContent own) <$> case viewScope grant of
                WholeCollection _ -> fmap ReadableCollection <$> listArticles reader view focus
                OneArticle _ identifier -> fmap ReadableArticle <$> readArticle reader identifier

-- | Continue with the description of the bound grant, or end with the failure to read it.
withGrant :: (e <: es) => GrantReader e -> (DescribedGrant -> Eff es (Either Failure a)) -> Eff es (Either Failure a)
withGrant grants continue = do
    described <- describeGrant grants
    case described of
        Left failure -> pure (Left failure)
        Right own -> continue own

-- | What a page needs that only some holders get, or the page of the bearer, which every other holder gets instead.
data Reserved content
    = Reserved content
    | OwnPage PageContent

-- | What the page with the forms for links needs, for the article in the address, or for 'Nothing' for the scope of the bound grant, which also decides if it is an article.
showShared :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleReader e2 -> View -> Maybe (Maybe ArticleId) -> Eff es (Either Failure (Reserved (DescribedGrant, Shared)))
showShared grants reader view chosen = withGrant grants $ \own@(DescribedGrant _ grant) -> do
    let target = case (ownScope grant, chosen) of
            (LinkToCollection, Just named) -> LinkToArticle <$> named
            (scope, _) -> Just scope
    if mayShare grant (fromMaybe LinkToCollection target)
        then
            fmap (Reserved . (own,)) <$> case target of
                Just LinkToCollection -> pure (Right SharedCollection)
                Just (LinkToArticle identifier) -> article grant identifier
                Nothing -> pure (Right SharedNothing)
        else fmap OwnPage <$> showPage grants reader view Nothing
  where
    article grant identifier
        | ReadArticles `Set.notMember` viewPermissions grant = pure (Right (SharedArticle identifier Nothing))
        | otherwise = fmap (maybe SharedNothing (SharedArticle identifier . Just . articleTitle . revisedValue)) <$> readArticle reader identifier

-- | The links below the bound grant, with what this grant permits.
showLinks :: (e1 <: es, e2 <: es, e3 <: es) => GrantReader e1 -> ArticleReader e2 -> LinkInspector e3 -> View -> Eff es (Either Failure (Reserved (GrantView, LinkList)))
showLinks grants reader inspector view = withGrant grants $ \(DescribedGrant _ grant) ->
    if mayInspectLinks grant
        then fmap (Reserved . (grant,)) <$> listLinks inspector
        else fmap OwnPage <$> showPage grants reader view Nothing

-- | The number of articles in the collection of an owner.
showDeletion :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleReader e2 -> View -> Eff es (Either Failure (Reserved Int))
showDeletion grants reader view = fmap content <$> showPage grants reader view Nothing
  where
    content = \case
        PageContent (DescribedGrant _ grant) (ReadableCollection listing) | mayDeleteCollection grant -> Reserved (sizeAll (listingSizes listing))
        page -> OwnPage page

-- | Continue if the bound grant permits a submission, with the same denial for a grant that doesn’t and an unusable bearer.
whenPermitted :: (e <: es) => GrantReader e -> (GrantView -> Bool) -> (GrantView -> Eff es (Either Failure outcome)) -> Eff es (Either Failure outcome)
whenPermitted grants permits continue = withGrant grants $ \(DescribedGrant _ grant) ->
    if permits grant then continue grant else pure (Left Denied)

-- | The result of a submitted addition.
data SubmitOutcome
    = Submitted
    | -- | The addition was not applied; the page belongs to a holder who may add.
      SubmitRejected AddInput PageContent

submitArticle :: (e1 <: es, e2 <: es, e3 <: es, e4 <: es) => GrantReader e1 -> ArticleReader e2 -> ArticleWriter e3 -> Maybe (PublicWeb e4) -> View -> Text -> Text -> Eff es (Either Failure SubmitOutcome)
submitArticle grants reader writer available view url title =
    whenPermitted grants mayAddArticles $ \_ -> case validateAdd available url title of
        Left problems -> reject problems Nothing
        Right (validUrl, chosen) -> do
            added <- either (\web -> addWithFetchedTitle web writer validUrl) (addArticle writer validUrl) chosen
            case added of
                Left failure -> pure (Left failure)
                Right Accepted -> pure (Right Submitted)
                Right AlreadyStored -> reject [StoredUrl] (Just (FindUrl validUrl))
                Right CollectionFull -> reject [FullCollection] Nothing
  where
    reject problems focus = fmap (SubmitRejected (AddInput url title problems)) <$> showPage grants reader view focus

-- | The result of a submitted edit or read state.
data ChangeOutcome
    = Changed
    | -- | The edit was not applied; the page shows the current state of the article.
      ChangeRejected RejectedEdit PageContent
    | -- | The submitted revision is outside the range of stored revisions.
      ChangeMalformed

submitEdit :: (e1 <: es, e2 <: es, e3 <: es) => GrantReader e1 -> ArticleReader e2 -> ArticleWriter e3 -> View -> EditInput -> Eff es (Either Failure ChangeOutcome)
submitEdit grants reader writer view input@(EditInput identifier expected texts) =
    whenPermitted grants (\grant -> all (mayChange grant . fst) texts) $ \_ -> case validateEdit input of
        Left fields -> rejectChange grants reader view (RejectedInput input (InvalidFields fields))
        Right changes -> editArticle writer identifier changes expected >>= changeOutcome grants reader view (RejectedInput input StaleInput)
  where
    mayChange grant = \case
        TitleField -> mayChangeTitle grant identifier
        TagsField -> mayChangeTags grant identifier

submitState :: (e1 <: es, e2 <: es, e3 <: es) => GrantReader e1 -> ArticleReader e2 -> ArticleWriter e3 -> View -> StateInput -> Eff es (Either Failure ChangeOutcome)
submitState grants reader writer view (StateInput identifier expected state) =
    whenPermitted grants (`mayChangeReadState` identifier) $ \_ ->
        changeReadState writer identifier state expected >>= changeOutcome grants reader view (StaleState identifier)

{- | The outcome of a protected edit, which rejects the given stale edit if the article changed or no longer exists.
An article at the last revision can’t be edited until the operator repairs it, so exhaustion counts as a fault.
-}
changeOutcome :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleReader e2 -> View -> RejectedEdit -> Either EditFailure (Revised Article) -> Eff es (Either Failure ChangeOutcome)
changeOutcome grants reader view stale = \case
    Right _ -> pure (Right Changed)
    Left (OperationFailed failure) -> pure (Left failure)
    Left EditNotFound -> rejectChange grants reader view stale
    Left EditConflict -> rejectChange grants reader view stale
    Left EditInvalidRevision -> pure (Right ChangeMalformed)
    Left EditRevisionExhausted -> pure (Left (Fault Unavailable))

rejectChange :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleReader e2 -> View -> RejectedEdit -> Eff es (Either Failure ChangeOutcome)
rejectChange grants reader view rejected = fmap (ChangeRejected rejected) <$> showPage grants reader view (Just (ShowArticle (rejectedArticle rejected)))

-- | Delete an article and return the scope of the bound grant, which ended with the article if this is its scope.
submitDeletion :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleWriter e2 -> ArticleId -> Eff es (Either Failure Scope)
submitDeletion grants writer identifier =
    whenPermitted grants (`mayDeleteArticle` identifier) $ \grant ->
        fmap (const (viewScope grant)) <$> deleteArticle writer identifier

-- | The result of a request for a link.
data LinkOutcome
    = -- | The link, with the presenting grant and the requested name, which the Store doesn’t return.
      LinkIssued GrantView (Maybe LinkName) IssuedLink
    | -- | No link was issued; the page belongs to a holder who may issue links.
      LinkRejected LinkProblem PageContent

submitLink :: (e1 <: es, e2 <: es, e3 <: es) => GrantReader e1 -> ArticleReader e2 -> LinkIssuer e3 -> View -> LinkRequest -> Eff es (Either Failure LinkOutcome)
submitLink grants reader issuer view request =
    whenPermitted grants mayIssueLinks $ \grant -> do
        result <- issueLink issuer request
        case result of
            Left failure -> pure (Left failure)
            Right (Issued link) -> pure (Right (LinkIssued grant (requestedName request) link))
            Right ArticleMissing -> reject LinkArticleGone
            Right LinkLimitReached -> reject NoPlaceForLink
  where
    reject problem = fmap (LinkRejected problem) <$> showPage grants reader view Nothing

submitRevocation :: (e1 <: es, e2 <: es) => GrantReader e1 -> LinkRevoker e2 -> CapabilityId -> Eff es (Either Failure ())
submitRevocation grants revoker identifier = whenPermitted grants mayRevokeLinks (\_ -> revokeLink revoker identifier)

-- | The result of a request to delete the collection.
data DeletionOutcome
    = CollectionDeleted
    | -- | The owner didn’t confirm the deletion.
      DeletionUnconfirmed (Reserved Int)

submitCollectionDeletion :: (e1 <: es, e2 <: es, e3 <: es) => GrantReader e1 -> ArticleReader e2 -> CollectionDeleter e3 -> View -> Bool -> Eff es (Either Failure DeletionOutcome)
submitCollectionDeletion grants reader deleter view confirmed =
    whenPermitted grants mayDeleteCollection $ \_ ->
        if confirmed
            then fmap (const CollectionDeleted) <$> deleteCollection deleter
            else fmap DeletionUnconfirmed <$> showDeletion grants reader view
