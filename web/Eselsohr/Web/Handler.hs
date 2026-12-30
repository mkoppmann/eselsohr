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
    , showFeed
    , showImport
    , showExport
    , Outcome (..)
    , submitAddition
    , submitEdit
    , submitState
    , submitDeletion
    , CreatedLink (..)
    , submitLink
    , submitRevocation
    , submitOpening
    , DeletionOutcome (..)
    , submitCollectionDeletion
    , ImportOutcome (..)
    , submitImport
    ) where

import Bluefin.Eff (Eff, type (<:))
import Data.ByteString (ByteString)
import Data.Either (partitionEithers)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Eselsohr.Article (Article (..), Change (NewReadState))
import Eselsohr.BookmarkFile (readBookmarkFile)
import Eselsohr.Capability (Scope (..))
import Eselsohr.Fetch (PublicWeb)
import Eselsohr.Fetch.Addition (addWithFetchedTitle)
import Eselsohr.Id (ArticleId, CapabilityId)
import Eselsohr.Link (LinkRequest, OpeningValue)
import Eselsohr.Listing (Filter (..), Focus (..), Listing (..), View (..))
import Eselsohr.Store
import Eselsohr.Web.BearerPage (Occasion (..), Readable (..))
import Eselsohr.Web.Form (AddInput, AddProblem (..), EditField (..), EditInput (..), EditProblem (..), LinkProblem (..), RejectedEdit (..), StateInput (..), rejectedArticle, validateAdd, validateEdit)
import Eselsohr.Web.ImportPage (ImportProblem (..), ImportReport (..))
import Eselsohr.Web.Offer
import Eselsohr.Web.SharePage (Shared (..))

-- | The content of a page, or what the page of a one-time link needs that nobody has opened.
data Shown content
    = Shown content
    | OpeningOffered DescribedUnopened OpeningValue

-- | Continue with the bound grant if it is usable.
showUsable :: (e <: es) => GrantReader e -> OpeningOfferer e -> (DescribedGrant -> Eff es (Either Failure content)) -> Eff es (Either Failure (Shown content))
showUsable grants offerer continue = do
    described <- describeGrant grants
    case described of
        Left failure -> pure (Left failure)
        Right (UnopenedGrant unopened) -> Right . OpeningOffered unopened <$> offerOpening offerer
        Right (UsableGrant own) -> fmap Shown <$> continue own

-- | What the bound grant permits, and what it lets its holder read.
data PageContent = PageContent DescribedGrant Readable

showPage :: (e <: es) => ArticleReader e -> View -> Maybe Focus -> DescribedGrant -> Eff es (Either Failure PageContent)
showPage reader view focus own@(DescribedGrant _ grant)
    | mayReadArticles grant = fmap (PageContent own) <$> readable
    | otherwise = pure (Right (PageContent own NothingReadable))
  where
    readable = case summaryScope grant of
        WholeCollection -> fmap ReadableCollection <$> listArticles reader view focus
        OneArticle identifier -> fmap ReadableArticle <$> readArticle reader identifier

-- | What a page needs that only some holders get, or the page of the bearer for the others.
data Reserved content
    = Reserved content
    | OwnPage PageContent

{- | What the page with the forms for links needs, for the article of the bound grant or, if it covers the collection, for the article in the address or, without one, the collection.
A malformed identifier or an article that is gone never leads to forms for the collection.
-}
showShared :: (e <: es) => ArticleReader e -> View -> Maybe (Maybe ArticleId) -> DescribedGrant -> Eff es (Either Failure (Reserved (DescribedGrant, Shared)))
showShared reader view chosen own@(DescribedGrant _ grant) = do
    let target = case (summaryScope grant, chosen) of
            (WholeCollection, Just named) -> OneArticle <$> named
            (scope, _) -> Just scope
    if mayShare grant (fromMaybe WholeCollection target)
        then
            fmap (Reserved . (own,)) <$> case target of
                Just WholeCollection -> pure (Right SharedCollection)
                Just (OneArticle identifier) -> article identifier
                Nothing -> pure (Right SharedNothing)
        else fmap OwnPage <$> showPage reader view Nothing own
  where
    article identifier
        | not (mayReadArticles grant) = pure (Right (SharedArticle identifier Nothing))
        | otherwise = fmap (maybe SharedNothing (SharedArticle identifier . Just . articleTitle . revisedValue)) <$> readArticle reader identifier

showLinks :: (e <: es) => ArticleReader e -> LinkInspector e -> View -> DescribedGrant -> Eff es (Either Failure (Reserved (GrantSummary, LinkList)))
showLinks reader inspector view own@(DescribedGrant _ grant)
    | mayInspectLinks grant = fmap (Reserved . (grant,)) <$> listLinks inspector
    | otherwise = fmap OwnPage <$> showPage reader view Nothing own

showDeletion :: (e <: es) => ArticleReader e -> View -> DescribedGrant -> Eff es (Either Failure (Reserved Int))
showDeletion reader view = fmap (fmap content) . showPage reader view Nothing
  where
    content = \case
        PageContent (DescribedGrant _ grant) (ReadableCollection listing) | mayDeleteCollection grant -> Reserved (listingTotal listing)
        page -> OwnPage page

-- | The newest articles within the limits of a view, also those marked as read, because feed readers would otherwise miss what somebody marks before their next request.
showFeed :: (e <: es) => ArticleReader e -> View -> DescribedGrant -> Eff es (Either Failure (Reserved (DescribedGrant, Listing (Revised Article))))
showFeed reader view own@(DescribedGrant _ grant)
    | hasFeed grant = fmap (Reserved . (own,)) <$> listArticles reader view{viewFilter = Everything, viewPage = 1} Nothing
    | otherwise = fmap OwnPage <$> showPage reader view Nothing own

showImport :: (e <: es) => ArticleReader e -> View -> DescribedGrant -> Eff es (Either Failure (Reserved ()))
showImport reader view own@(DescribedGrant _ grant)
    | mayImportBookmarks grant = pure (Right (Reserved ()))
    | otherwise = fmap OwnPage <$> showPage reader view Nothing own

-- | Every article of the collection, for which the given action takes a place for an export if one is free.
showExport :: (e <: es) => ArticleReader e -> Eff es Bool -> View -> DescribedGrant -> Eff es (Either Failure (Reserved [Article]))
showExport reader takePlace view own@(DescribedGrant _ grant)
    | mayExportArticles grant = do
        taken <- takePlace
        if taken then fmap Reserved <$> readAllArticles reader else pure (Left (Fault Busy))
    | otherwise = fmap OwnPage <$> showPage reader view Nothing own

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

-- | A submission was applied, or it changed nothing and gets the current page, which tells the holder why.
data Outcome done
    = Applied done
    | Rejected Occasion PageContent

reject :: (e <: es) => GrantReader e -> ArticleReader e -> View -> Maybe Focus -> (GrantSummary -> Occasion) -> Eff es (Either Failure (Outcome done))
reject grants reader view focus occasion = fmap rejected <$> withGrant grants (showPage reader view focus)
  where
    rejected page@(PageContent (DescribedGrant _ grant) _) = Rejected (occasion grant) page

-- | Add an article, whose title may only be empty if there is a t'PublicWeb', which then looks for one.
submitAddition :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleReader e1 -> ArticleWriter e1 -> Maybe (PublicWeb e2) -> View -> AddInput -> Eff es (Either Failure (Outcome ()))
submitAddition grants reader writer web view input =
    whenPermitted grants mayAddArticles $ \_ -> case validateAdd web input of
        Left entries -> rejectFor Nothing (InvalidEntries entries)
        Right (url, title) -> do
            added <- either (\source -> addWithFetchedTitle source writer url) (addArticle writer url) title
            case added of
                Left failure -> pure (Left failure)
                Right Accepted -> pure (Right (Applied ()))
                Right AlreadyStored -> rejectFor (Just (FindUrl url)) StoredUrl
                Right CollectionFull -> rejectFor Nothing FullCollection
                Right LinkUsedUp -> rejectFor Nothing UsedUpLink
  where
    -- Others can use the link up at any moment, and its page then has no form in which the holder could correct something.
    rejectFor focus problem = reject grants reader view focus $ \grant ->
        AdditionRejected input (if isUsedUp grant then UsedUpLink else problem)

-- | Change the title, the tags, or both, if the grant may change everything that the edit names.
submitEdit :: (e <: es) => GrantReader e -> ArticleReader e -> ArticleWriter e -> View -> EditInput -> Eff es (Either Failure (Outcome ()))
submitEdit grants reader writer view input@(EditInput identifier expected texts) =
    whenPermitted grants (\grant -> all (mayChange grant . fst) texts) $ \_ -> case validateEdit input of
        Left fields -> rejectEdit grants reader view (RejectedInput input (InvalidFields fields))
        Right changes -> editArticle writer identifier changes expected >>= editOutcome grants reader view (RejectedInput input StaleInput)
  where
    mayChange grant = \case
        TitleField -> mayChangeTitle grant identifier
        TagsField -> mayChangeTags grant identifier

submitState :: (e <: es) => GrantReader e -> ArticleReader e -> ArticleWriter e -> View -> StateInput -> Eff es (Either Failure (Outcome ()))
submitState grants reader writer view (StateInput identifier expected state) =
    whenPermitted grants (`mayChangeReadState` identifier) $ \_ ->
        editArticle writer identifier (NewReadState state :| []) expected >>= editOutcome grants reader view (StaleState identifier)

-- | The outcome of a protected edit, which rejects the given stale edit after a conflict.
editOutcome :: (e <: es) => GrantReader e -> ArticleReader e -> View -> RejectedEdit -> Either Failure EditResult -> Eff es (Either Failure (Outcome ()))
editOutcome grants reader view stale = \case
    Left failure -> pure (Left failure)
    Right Edited -> pure (Right (Applied ()))
    Right EditConflict -> rejectEdit grants reader view stale

rejectEdit :: (e <: es) => GrantReader e -> ArticleReader e -> View -> RejectedEdit -> Eff es (Either Failure (Outcome ()))
rejectEdit grants reader view edit = reject grants reader view (Just (ShowArticle (rejectedArticle edit))) (const (EditRejected edit))

-- | Delete an article and return the scope of the bound grant, which ended with the article if this is its scope.
submitDeletion :: (e <: es) => GrantReader e -> ArticleWriter e -> ArticleId -> Eff es (Either Failure Scope)
submitDeletion grants writer identifier =
    whenPermitted grants (`mayDeleteArticle` identifier) $ \grant ->
        fmap (const (summaryScope grant)) <$> deleteArticle writer identifier

-- | A link with the presenting grant and the request, since the Store returns neither the name nor whether this is a one-time link.
data CreatedLink = CreatedLink GrantSummary LinkRequest IssuedLink

submitLink :: (e <: es) => GrantReader e -> ArticleReader e -> LinkIssuer e -> View -> LinkRequest -> Eff es (Either Failure (Outcome CreatedLink))
submitLink grants reader issuer view request =
    whenPermitted grants mayIssueLinks $ \grant -> do
        result <- issueLink issuer request
        case result of
            Left failure -> pure (Left failure)
            Right (Issued link) -> pure (Right (Applied (CreatedLink grant request link)))
            Right ArticleMissing -> rejectFor LinkArticleGone
            Right LinkLimitReached -> rejectFor NoPlaceForLink
  where
    rejectFor problem = reject grants reader view Nothing (const (NoLinkCreated problem))

submitRevocation :: (e <: es) => GrantReader e -> LinkRevoker e -> CapabilityId -> Eff es (Either Failure ())
submitRevocation grants revoker identifier = whenPermitted grants mayRevokeLinks (\_ -> revokeLink revoker identifier)

{- | Open the bound link if nobody has, and return its new bearer, also for a repetition of the submission that opened it.
The description comes first, so an invalid bearer never waits until it could write.
If neither returns a bearer, a fault wins over a denial, because the link may still be unopened.
-}
submitOpening :: (e <: es) => GrantReader e -> LinkOpener e -> OpeningValue -> Eff es (Either Failure Text)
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

submitCollectionDeletion :: (e <: es) => GrantReader e -> ArticleReader e -> CollectionDeleter e -> View -> Bool -> Eff es (Either Failure DeletionOutcome)
submitCollectionDeletion grants reader deleter view confirmed =
    whenPermitted grants mayDeleteCollection $ \_ ->
        if confirmed
            then fmap (const CollectionDeleted) <$> deleteCollection deleter
            else fmap DeletionUnconfirmed <$> withGrant grants (showDeletion reader view)

data ImportOutcome refusal
    = -- | The request contains no complete file.
      FileRefused refusal
    | ImportRejected ImportProblem
    | ImportFinished ImportReport

{- | Import the file that the given action receives, which only runs if the grant permits an import, because a file can be large.
The whole file is read before the import waits for the collection.
-}
submitImport :: (e <: es) => GrantReader e -> BookmarkImporter e -> Eff es (Either Failure (Either refusal ByteString)) -> Eff es (Either Failure (ImportOutcome refusal))
submitImport grants importer receive = whenPermitted grants mayImportBookmarks $ \_ -> do
    received <- receive
    case received of
        Left failure -> pure (Left failure)
        Right (Left refusal) -> pure (Right (FileRefused refusal))
        Right (Right file) -> case partitionEithers <$> readBookmarkFile file of
            Left problem -> pure (Right (ImportRejected (UnusableFile problem)))
            Right (unusable, bookmarks) -> fmap (outcome unusable bookmarks) <$> importBookmarks importer bookmarks
  where
    outcome unusable bookmarks = \case
        Imported added -> ImportFinished (ImportReport unusable (length bookmarks) added)
        NotEnoughPlaces new free -> ImportRejected (TooFewPlaces new free)
