{- |
Module      : Eselsohr.Web.Handler
Description : Application functions behind the web routes

Each function receives only the capabilities that it needs, and those of the Store are bound to the presented bearer, so a function that shows a page can’t change anything.
The grant decides what 'showPage' reads, and a t'View' changes nothing there for a grant limited to one article or without ReadArticles.
A page that only some holders get is replaced by the page of the bearer for all others.
Each request for a page starts with 'showUsable', so a one-time link that nobody has opened gets the same offer to open it everywhere.
Its submissions are denied like those of an invalid link, except for 'submitOpening'.

Each submission except the opening is first checked against the bound grant with "Eselsohr.Web.Offer", so a grant that doesn’t permit it is denied for every input and never starts a write transaction or a fetch.
This check grants nothing, because the protected operation authorizes the submission again.
Only 'mayIssueLinks' denies more than this operation, namely links below one that can pass on nothing useful.

A rejected submission comes with the current page, where the holder can correct it unless the link is used up, and a t'Focus' finds an edited or already stored article wherever it is now.
Without ReadArticles, the outcome of an addition is the same for a new and a stored URL.
The outcome of a deletion or a revocation is the same if the article or the link doesn’t exist.

A t'Failure' of a Store call ends each function except 'submitOpening' and is passed on, so a revocation between two calls is a denial too, the same as for a missing permission or an unusable bearer.
-}
module Eselsohr.Web.Handler
    ( Shown (..)
    , showUsable
    , PageContent (..)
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
    , submitOpening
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
import Eselsohr.Link (LinkRequest, LinkScope (..), OpeningValue)
import Eselsohr.Listing (Focus (..), Listing (..), View)
import Eselsohr.Store
import Eselsohr.Web.Form (AddInput (..), AddProblem (..), EditField (..), EditInput (..), EditProblem (..), LinkProblem (..), RejectedEdit (..), StateInput (..), rejectedArticle, validateAdd, validateEdit)
import Eselsohr.Web.Offer
import Eselsohr.Web.Page (Readable (..))
import Eselsohr.Web.SharePage (Shared (..))

-- | The content of a page, or what the page of a one-time link needs that nobody has opened.
data Shown content
    = Shown content
    | OpeningOffered DescribedUnopened OpeningValue

-- | Continue with the bound grant if it is usable.
showUsable :: (e1 <: es, e2 <: es) => GrantReader e1 -> OpeningOfferer e2 -> (DescribedGrant -> Eff es (Either Failure content)) -> Eff es (Either Failure (Shown content))
showUsable grants offerer continue = do
    described <- describeGrant grants
    case described of
        Left failure -> pure (Left failure)
        Right (UnopenedGrant unopened) -> Right . OpeningOffered unopened <$> offerOpening offerer
        Right (UsableGrant own) -> fmap Shown <$> continue own

-- | What the bound grant permits, and what it lets its holder read.
data PageContent = PageContent DescribedGrant Readable

showPage :: (e <: es) => ArticleReader e -> View -> Maybe Focus -> DescribedGrant -> Eff es (Either Failure PageContent)
showPage reader view focus own@(DescribedGrant _ grant) =
    if ReadArticles `Set.notMember` summaryPermissions grant
        then pure (Right (PageContent own NothingReadable))
        else
            fmap (PageContent own) <$> case summaryScope grant of
                WholeCollection _ -> fmap ReadableCollection <$> listArticles reader view focus
                OneArticle _ identifier -> fmap ReadableArticle <$> readArticle reader identifier

-- | What a page needs that only some holders get, or the page of the bearer for the others.
data Reserved content
    = Reserved content
    | OwnPage PageContent

{- | What the page with the forms for links needs, for the article of the bound grant or, if it covers the collection, for the article in the address or, without one, the collection.
A malformed identifier or an article that is gone never leads to forms for the collection.
-}
showShared :: (e <: es) => ArticleReader e -> View -> Maybe (Maybe ArticleId) -> DescribedGrant -> Eff es (Either Failure (Reserved (DescribedGrant, Shared)))
showShared reader view chosen own@(DescribedGrant _ grant) = do
    let target = case (ownScope grant, chosen) of
            (LinkToCollection, Just named) -> LinkToArticle <$> named
            (scope, _) -> Just scope
    if mayShare grant (fromMaybe LinkToCollection target)
        then
            fmap (Reserved . (own,)) <$> case target of
                Just LinkToCollection -> pure (Right SharedCollection)
                Just (LinkToArticle identifier) -> article identifier
                Nothing -> pure (Right SharedNothing)
        else fmap OwnPage <$> showPage reader view Nothing own
  where
    article identifier
        | ReadArticles `Set.notMember` summaryPermissions grant = pure (Right (SharedArticle identifier Nothing))
        | otherwise = fmap (maybe SharedNothing (SharedArticle identifier . Just . articleTitle . revisedValue)) <$> readArticle reader identifier

showLinks :: (e1 <: es, e2 <: es) => ArticleReader e1 -> LinkInspector e2 -> View -> DescribedGrant -> Eff es (Either Failure (Reserved (GrantSummary, LinkList)))
showLinks reader inspector view own@(DescribedGrant _ grant)
    | mayInspectLinks grant = fmap (Reserved . (grant,)) <$> listLinks inspector
    | otherwise = fmap OwnPage <$> showPage reader view Nothing own

showDeletion :: (e <: es) => ArticleReader e -> View -> DescribedGrant -> Eff es (Either Failure (Reserved Int))
showDeletion reader view = fmap (fmap content) . showPage reader view Nothing
  where
    content = \case
        PageContent (DescribedGrant _ grant) (ReadableCollection listing) | mayDeleteCollection grant -> Reserved (listingTotal listing)
        page -> OwnPage page

-- | Continue with the bound grant for a submission, which an unopened one never permits.
withGrant :: (e <: es) => GrantReader e -> (DescribedGrant -> Eff es (Either Failure a)) -> Eff es (Either Failure a)
withGrant grants continue = do
    described <- describeGrant grants
    case described of
        Left failure -> pure (Left failure)
        Right (UnopenedGrant _) -> pure (Left Denied)
        Right (UsableGrant own) -> continue own

-- | Continue if the bound grant permits a submission, with the same denial for a grant that doesn’t and an unusable bearer.
whenPermitted :: (e <: es) => GrantReader e -> (GrantSummary -> Bool) -> (GrantSummary -> Eff es (Either Failure outcome)) -> Eff es (Either Failure outcome)
whenPermitted grants permits continue = withGrant grants $ \(DescribedGrant _ grant) ->
    if permits grant then continue grant else pure (Left Denied)

data SubmitOutcome
    = Submitted
    | -- | The page belongs to a holder who may add.
      SubmitRejected AddInput PageContent

-- | Add an article, whose title may only be empty if there is a t'PublicWeb', which then looks for one.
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
                Right LinkUsedUp -> reject [UsedUpLink] Nothing
  where
    reject problems focus = fmap (rejected problems) <$> withGrant grants (showPage reader view focus)
    -- Others can use the link up at any moment, and its page then has no form in which the holder could correct something.
    rejected problems page@(PageContent (DescribedGrant _ grant) _) = SubmitRejected (AddInput url title (if isUsedUp grant then [UsedUpLink] else problems)) page

data ChangeOutcome
    = Changed
    | -- | The page shows the current state of the article.
      ChangeRejected RejectedEdit PageContent
    | -- | The submitted revision is outside of the range of stored revisions.
      ChangeMalformed

-- | Change the title, the tags, or both, if the grant may change everything that the edit names.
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
rejectChange grants reader view rejected = fmap (ChangeRejected rejected) <$> withGrant grants (showPage reader view (Just (ShowArticle (rejectedArticle rejected))))

-- | Delete an article and return the scope of the bound grant, which ended with the article if this is its scope.
submitDeletion :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleWriter e2 -> ArticleId -> Eff es (Either Failure Scope)
submitDeletion grants writer identifier =
    whenPermitted grants (`mayDeleteArticle` identifier) $ \grant ->
        fmap (const (summaryScope grant)) <$> deleteArticle writer identifier

data LinkOutcome
    = -- | The link with the presenting grant and the request, since the Store returns neither the name nor whether this is a one-time link.
      LinkIssued GrantSummary LinkRequest IssuedLink
    | -- | The page belongs to a holder who may issue links.
      LinkRejected LinkProblem PageContent

submitLink :: (e1 <: es, e2 <: es, e3 <: es) => GrantReader e1 -> ArticleReader e2 -> LinkIssuer e3 -> View -> LinkRequest -> Eff es (Either Failure LinkOutcome)
submitLink grants reader issuer view request =
    whenPermitted grants mayIssueLinks $ \grant -> do
        result <- issueLink issuer request
        case result of
            Left failure -> pure (Left failure)
            Right (Issued link) -> pure (Right (LinkIssued grant request link))
            Right ArticleMissing -> reject LinkArticleGone
            Right LinkLimitReached -> reject NoPlaceForLink
  where
    reject problem = fmap (LinkRejected problem) <$> withGrant grants (showPage reader view Nothing)

submitRevocation :: (e1 <: es, e2 <: es) => GrantReader e1 -> LinkRevoker e2 -> CapabilityId -> Eff es (Either Failure ())
submitRevocation grants revoker identifier = whenPermitted grants mayRevokeLinks (\_ -> revokeLink revoker identifier)

{- | Open the bound link if nobody has, and return its new bearer, also for a repetition of the submission that opened it.
The description comes first, so an invalid bearer never waits until it could write.
If neither returns a bearer, a fault wins over a denial, because the link may still be unopened.
-}
submitOpening :: (e1 <: es, e2 <: es) => GrantReader e1 -> LinkOpener e2 -> OpeningValue -> Eff es (Either Failure Text)
submitOpening grants opener value = do
    described <- describeGrant grants
    case described of
        Left Denied -> openedLink opener value
        Left (Fault fault) -> pure (Left (Fault fault))
        Right (UsableGrant _) -> pure (Left Denied)
        Right (UnopenedGrant _) -> do
            result <- openLink opener value
            case result of
                Right bearer -> pure (Right bearer)
                Left Denied -> openedLink opener value
                Left (Fault fault) -> either (const (Left (Fault fault))) Right <$> openedLink opener value

data DeletionOutcome
    = CollectionDeleted
    | -- | The owner didn’t confirm the deletion.
      DeletionUnconfirmed (Reserved Int)

submitCollectionDeletion :: (e1 <: es, e2 <: es, e3 <: es) => GrantReader e1 -> ArticleReader e2 -> CollectionDeleter e3 -> View -> Bool -> Eff es (Either Failure DeletionOutcome)
submitCollectionDeletion grants reader deleter view confirmed =
    whenPermitted grants mayDeleteCollection $ \_ ->
        if confirmed
            then fmap (const CollectionDeleted) <$> deleteCollection deleter
            else fmap DeletionUnconfirmed <$> withGrant grants (showDeletion reader view)
