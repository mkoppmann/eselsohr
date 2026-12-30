{-# LANGUAGE DerivingVia #-}

{- |
Module      : Eselsohr.Store
Description : Capabilities to use a collection with one presented bearer

Each capability is bound to one presented bearer, and a function can use only those that its caller passes to it.
So code that receives only an t'ArticleReader' and a t'GrantReader' changes nothing, whatever their bearer permits.
Holding a capability proves no current authority, because every operation except 'offerOpening' authenticates the bearer, or for 'openedLink' the one that replaced it, and checks what it permits, in the same transaction as its work.
The type parameter is the scope of the computation that a capability was made for, which keeps cooperating code without unrestricted IO from returning or storing the capability beyond it.
Application code names no collection, connection, path, or clock, and this module provides no way to bind a bearer.

"Eselsohr.Authorization" decides what each operation requires, and 'describeGrant' tells in advance what the bound grant permits.
A submitted revision is untrusted: it is compared with storage only after authorization, and any mismatch is a conflict, even if the edit would change nothing.
Every result with a deadline also contains the time of its transaction, so that a caller without a clock can tell how much time is left.

> retitle :: (e1 <: es, e2 <: es) => ArticleReader e1 -> ArticleWriter e2 -> ArticleId -> Title -> Eff es (Either Failure EditResult)
> retitle reader writer identifier title = do
>     stored <- readArticle reader identifier
>     case stored of
>         Left failure -> pure (Left failure)
>         Right Nothing -> pure (Right EditConflict)
>         Right (Just (Revised _ current)) -> editArticle writer identifier (NewTitle title :| []) current

A t'StoreFault' reports contention, corruption, or unavailable storage, and is never a denial.
No failure contains submitted or stored data.
-}
module Eselsohr.Store
    ( -- * Revisions
      Revision (..)
    , Revised (..)

      -- * Failures
    , StoreFault (..)
    , Failure (..)

      -- * Describing grants
    , GrantReader (..)
    , GrantDescription (..)
    , DescribedGrant (..)
    , DescribedUnopened (..)
    , GrantSummary (..)
    , summarize
    , describeGrant

      -- * Reading articles
    , ArticleReader (..)
    , readArticle
    , listArticles
    , readAllArticles

      -- * Writing articles
    , ArticleWriter (..)
    , AddResult (..)
    , previewAddition
    , addArticle
    , EditResult (..)
    , editArticle
    , deleteArticle

      -- * Importing bookmarks
    , BookmarkImporter (..)
    , ImportResult (..)
    , importBookmarks

      -- * Issuing links
    , LinkIssuer (..)
    , IssueResult (..)
    , IssuedLink (..)
    , issueLink

      -- * Opening one-time links
    , OpeningOfferer (..)
    , offerOpening
    , LinkOpener (..)
    , openLink
    , openedLink

      -- * Listing links
    , LinkInspector (..)
    , LinkList (..)
    , ListedLink (..)
    , LinkTarget (..)
    , listLinks

      -- * Revoking links
    , LinkRevoker (..)
    , revokeLink

      -- * Deleting the collection
    , CollectionDeleter (..)
    , deleteCollection
    ) where

import Bluefin.Compound (Generic, Handle, OneWayCoercible (..), OneWayCoercibleHandle (..), gOneWayCoercible, mapHandle)
import Bluefin.Eff (Eff, type (<:))
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.Tree (Tree)
import Eselsohr.Article (Article, Change, Title)
import Eselsohr.BookmarkFile (Bookmark)
import Eselsohr.Capability (GrantSnapshot (..), OneTime, Permissions, Scope, effectivePermissions, issuablePermissions)
import Eselsohr.Id (ArticleId, CapabilityId)
import Eselsohr.Link (LinkName, LinkRequest, OpeningValue)
import Eselsohr.Listing (Focus, Listing, View)
import Eselsohr.WebUrl (WebUrl)
import Numeric.Natural (Natural)

------------------------------------------------------------------------
-- Revisions
------------------------------------------------------------------------

newtype Revision = Revision Integer
    deriving stock (Eq, Ord, Show)

data Revised a = Revised
    { revisedValue :: a
    , revision :: Revision
    }
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- Failures
------------------------------------------------------------------------

-- | Another attempt can succeed after 'Busy', while the others need the operator.
data StoreFault = Busy | Corrupt | Unavailable
    deriving stock (Eq, Show)

-- | 'Denied' means that the bound bearer doesn’t permit the operation.
data Failure = Denied | Fault StoreFault
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- Describing grants
------------------------------------------------------------------------

newtype GrantReader e = GrantReader
    { describeGrantImpl :: Eff e (Either Failure GrantDescription)
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle GrantReader

instance (e <: es) => OneWayCoercible (GrantReader e) (GrantReader es) where
    oneWayCoercibleImpl = gOneWayCoercible

-- | A caller has to ask which of the two it got, so it can’t take an unopened grant for a usable one.
data GrantDescription
    = UsableGrant DescribedGrant
    | UnopenedGrant DescribedUnopened
    deriving stock (Eq, Show)

-- | What a grant permits, or will permit once it is opened, without its identifier, parent, depth, or petname.
data GrantSummary = GrantSummary
    { summaryPermissions :: Permissions
    -- ^ The 'effectivePermissions', so they contain Delegate exactly if the grant can issue a link.
    , summaryScope :: Scope
    , summaryExpiresAt :: Maybe UTCTime
    -- ^ Only the owner’s grant has none.
    , summaryIssuable :: Permissions
    -- ^ The 'issuablePermissions', of which there are none if the grant can’t issue a link.
    , summaryAdditionsLeft :: Maybe Natural
    -- ^ How many articles the grant can still add, if there is a limit. This can be zero although the grant has AddArticles.
    }
    deriving stock (Eq, Show)

summarize :: GrantSnapshot -> GrantSummary
summarize grant = GrantSummary (effectivePermissions grant) (grantScope grant) (grantExpiresAt grant) (issuablePermissions grant) (grantAdditionsLeft grant)

data DescribedGrant = DescribedGrant
    { describedAt :: UTCTime
    -- ^ The time of the transaction, which was before the expiration.
    , describedGrant :: GrantSummary
    }
    deriving stock (Eq, Show)

-- | A one-time grant that nobody has opened yet, which permits nothing, whatever the grant holds.
data DescribedUnopened = DescribedUnopened
    { unopenedDescribedAt :: UTCTime
    -- ^ The time of the transaction, which was before the expiration.
    , unopenedExpiresAt :: UTCTime
    }
    deriving stock (Eq, Show)

-- | This requires no permission, only a valid grant.
describeGrant :: (e <: es) => GrantReader e -> Eff es (Either Failure GrantDescription)
describeGrant = describeGrantImpl . mapHandle

------------------------------------------------------------------------
-- Reading articles
------------------------------------------------------------------------

data ArticleReader e = ArticleReader
    { readArticleImpl :: ArticleId -> Eff e (Either Failure (Maybe (Revised Article)))
    , listArticlesImpl :: View -> Maybe Focus -> Eff e (Either Failure (Listing (Revised Article)))
    , readAllArticlesImpl :: Eff e (Either Failure [Article])
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle ArticleReader

instance (e <: es) => OneWayCoercible (ArticleReader e) (ArticleReader es) where
    oneWayCoercibleImpl = gOneWayCoercible

-- | Read an article, or return 'Nothing' if it doesn’t exist.
readArticle :: (e <: es) => ArticleReader e -> ArticleId -> Eff es (Either Failure (Maybe (Revised Article)))
readArticle = readArticleImpl . mapHandle

-- | List the page of a view, which requires a grant for the whole collection.
listArticles :: (e <: es) => ArticleReader e -> View -> Maybe Focus -> Eff es (Either Failure (Listing (Revised Article)))
listArticles = listArticlesImpl . mapHandle

-- | Read every article, the newest first, which requires a grant for the whole collection and the memory for all of them.
readAllArticles :: (e <: es) => ArticleReader e -> Eff es (Either Failure [Article])
readAllArticles = readAllArticlesImpl . mapHandle

------------------------------------------------------------------------
-- Writing articles
------------------------------------------------------------------------

data ArticleWriter e = ArticleWriter
    { previewAdditionImpl :: WebUrl -> Eff e (Either Failure AddResult)
    , addArticleImpl :: WebUrl -> Title -> Eff e (Either Failure AddResult)
    , editArticleImpl :: ArticleId -> NonEmpty Change -> Revision -> Eff e (Either Failure EditResult)
    , deleteArticleImpl :: ArticleId -> Eff e (Either Failure ())
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle ArticleWriter

instance (e <: es) => OneWayCoercible (ArticleWriter e) (ArticleWriter es) where
    oneWayCoercibleImpl = gOneWayCoercible

data AddResult
    = -- | The article was added or, for a grant without ReadArticles, the collection may already have stored its URL.
      Accepted
    | -- | The collection already stored the URL, so nothing was added; only a grant with ReadArticles receives this.
      AlreadyStored
    | -- | The collection has as many articles as the operator allows, or more, so nothing was added, whether it stores the URL or not.
      CollectionFull
    | -- | The bound grant has no addition left, so nothing was added, whatever the collection contains.
      LinkUsedUp
    deriving stock (Eq, Show)

{- | The result that 'addArticle' would have now, without adding anything, so that a caller knows it before slow work such as a fetch.
It authorizes nothing, because the later addition checks everything again and can return something else.
-}
previewAddition :: (e <: es) => ArticleWriter e -> WebUrl -> Eff es (Either Failure AddResult)
previewAddition = previewAdditionImpl . mapHandle

{- | Add an article, unless the link is used up, the collection is full, or it already stores the URL.
Each 'Accepted' addition uses up one of those that a limited grant has left.
One result tells an add-only holder nothing else about the collection than whether it is full.
Many additions tell more: how many places are free, roughly how many articles there are, and at the last free place which URLs are stored.
-}
addArticle :: (e <: es) => ArticleWriter e -> WebUrl -> Title -> Eff es (Either Failure AddResult)
addArticle = addArticleImpl . mapHandle

data EditResult
    = Edited
    | -- | The article has another revision than the expected one, or no longer exists, so nothing changed.
      EditConflict
    deriving stock (Eq, Show)

-- | Apply either all changes or none, each of which needs its own permission beside ReadArticles.
editArticle :: (e <: es) => ArticleWriter e -> ArticleId -> NonEmpty Change -> Revision -> Eff es (Either Failure EditResult)
editArticle = editArticleImpl . mapHandle

-- | Delete an article and the grants scoped to it, with the same result if it no longer exists.
deleteArticle :: (e <: es) => ArticleWriter e -> ArticleId -> Eff es (Either Failure ())
deleteArticle = deleteArticleImpl . mapHandle

------------------------------------------------------------------------
-- Importing bookmarks
------------------------------------------------------------------------

newtype BookmarkImporter e = BookmarkImporter
    { importBookmarksImpl :: [Bookmark] -> Eff e (Either Failure ImportResult)
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle BookmarkImporter

instance (e <: es) => OneWayCoercible (BookmarkImporter e) (BookmarkImporter es) where
    oneWayCoercibleImpl = gOneWayCoercible

data ImportResult
    = -- | The bookmarks that became articles.
      Imported [Bookmark]
    | -- | The number of new articles and the smaller one of free places, so nothing was added.
      NotEnoughPlaces Int Int

{- | Add an article for each bookmark whose URL is neither stored nor that of an earlier one, or none of them if they exceed the quota.
This requires ReadArticles, AddArticles, ChangeTags, and ChangeReadState on the whole collection, and no limit of additions.
Every bookmark is evaluated before the import waits for its turn, so that reading a file doesn’t keep others waiting.
-}
importBookmarks :: (e <: es) => BookmarkImporter e -> [Bookmark] -> Eff es (Either Failure ImportResult)
importBookmarks = importBookmarksImpl . mapHandle

------------------------------------------------------------------------
-- Issuing links
------------------------------------------------------------------------

newtype LinkIssuer e = LinkIssuer
    { issueLinkImpl :: LinkRequest -> Eff e (Either Failure IssueResult)
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle LinkIssuer

instance (e <: es) => OneWayCoercible (LinkIssuer e) (LinkIssuer es) where
    oneWayCoercibleImpl = gOneWayCoercible

data IssueResult
    = Issued IssuedLink
    | -- | The link was to be limited to an article that the collection doesn’t store, which a holder learns even without ReadArticles.
      ArticleMissing
    | -- | The collection has reached the limit of links for the bound grant.
      LinkLimitReached
    deriving stock (Eq)

-- | It has no text representation, so that nothing shows the bearer by accident.
data IssuedLink = IssuedLink
    { issuedBearer :: Text
    , issuedAt :: UTCTime
    -- ^ The time from which the deadline was computed, in whole microseconds like the deadline itself.
    , issuedGrant :: GrantSummary
    -- ^ What a one-time link permits once it is opened. The deadline can be earlier than requested.
    }
    deriving stock (Eq)

{- | Issue a link below the bound grant, which requires Delegate.
Permissions and a scope beyond the bound grant are denied, also AddArticles if its additions are limited, while a lifetime beyond its deadline ends there.
Nothing stores the new bearer, so a caller that loses it can’t get it again.
-}
issueLink :: (e <: es) => LinkIssuer e -> LinkRequest -> Eff es (Either Failure IssueResult)
issueLink = issueLinkImpl . mapHandle

------------------------------------------------------------------------
-- Opening one-time links
------------------------------------------------------------------------

newtype OpeningOfferer e = OpeningOfferer
    { offerOpeningImpl :: Eff e OpeningValue
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle OpeningOfferer

instance (e <: es) => OneWayCoercible (OpeningOfferer e) (OpeningOfferer es) where
    oneWayCoercibleImpl = gOneWayCoercible

-- | A new random value for a form that opens the bound link, without checking whether the link can be opened.
offerOpening :: (e <: es) => OpeningOfferer e -> Eff es OpeningValue
offerOpening = offerOpeningImpl . mapHandle

data LinkOpener e = LinkOpener
    { openLinkImpl :: OpeningValue -> Eff e (Either Failure Text)
    , openedLinkImpl :: OpeningValue -> Eff e (Either Failure Text)
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle LinkOpener

instance (e <: es) => OneWayCoercible (LinkOpener e) (LinkOpener es) where
    oneWayCoercibleImpl = gOneWayCoercible

{- | Open the bound link and return its new bearer, which nothing stores.
The bound bearer is denied from then on, also for this operation.
Only a one-time link that nobody has opened can be opened.
After a fault, it can be open nevertheless, and 'openedLink' then returns its new bearer.
If that is denied, the link may still be unopened, so the caller has to report the fault.
-}
openLink :: (e <: es) => LinkOpener e -> OpeningValue -> Eff es (Either Failure Text)
openLink = openLinkImpl . mapHandle

{- | The bearer that 'openLink' returned for the same bound bearer and value, as long as it is valid, without changing anything.
So a submission can be repeated, while another value is denied.
-}
openedLink :: (e <: es) => LinkOpener e -> OpeningValue -> Eff es (Either Failure Text)
openedLink = openedLinkImpl . mapHandle

------------------------------------------------------------------------
-- Listing links
------------------------------------------------------------------------

newtype LinkInspector e = LinkInspector
    { listLinksImpl :: Eff e (Either Failure LinkList)
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle LinkInspector

instance (e <: es) => OneWayCoercible (LinkInspector e) (LinkInspector es) where
    oneWayCoercibleImpl = gOneWayCoercible

data LinkList = LinkList
    { listedAt :: UTCTime
    -- ^ The time of the transaction, which decides which of the links have expired.
    , listedLinks :: [Tree ListedLink]
    -- ^ The links issued with the bound grant itself, the newest first, each above those issued below it.
    }
    deriving stock (Eq, Show)

data ListedLink = ListedLink
    { linkId :: CapabilityId
    , linkName :: Maybe LinkName
    , linkPermissions :: Permissions
    -- ^ What a one-time link permits once it is opened.
    , linkTarget :: LinkTarget
    , linkExpiresAt :: UTCTime
    , linkOneTime :: Maybe OneTime
    -- ^ There is no value for a usual link.
    , linkAdditionsLeft :: Maybe Natural
    -- ^ How many articles the link can still add, if there is a limit.
    , linkRank :: Int
    -- ^ How many of the listed links are newer.
    }
    deriving stock (Eq, Show)

data LinkTarget
    = EveryArticle
    | -- | The title is missing if the bound grant may not read it, and the identifier always, because such a grant could use it.
      SingleArticle (Maybe Title)
    deriving stock (Eq, Show)

{- | List the links below the bound grant, including expired ones.
This requires InspectLinks, and the result contains no bearer and nothing about the bound grant or any grant beside or above it.
-}
listLinks :: (e <: es) => LinkInspector e -> Eff es (Either Failure LinkList)
listLinks = listLinksImpl . mapHandle

------------------------------------------------------------------------
-- Revoking links
------------------------------------------------------------------------

newtype LinkRevoker e = LinkRevoker
    { revokeLinkImpl :: CapabilityId -> Eff e (Either Failure ())
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle LinkRevoker

instance (e <: es) => OneWayCoercible (LinkRevoker e) (LinkRevoker es) where
    oneWayCoercibleImpl = gOneWayCoercible

{- | End a link below the bound grant and every link below that one, which requires RevokeLinks.
The result is the same if the link no longer exists, while every other link is denied, including the bound one.
An operation that was authorized before may still finish.
-}
revokeLink :: (e <: es) => LinkRevoker e -> CapabilityId -> Eff es (Either Failure ())
revokeLink = revokeLinkImpl . mapHandle

------------------------------------------------------------------------
-- Deleting the collection
------------------------------------------------------------------------

newtype CollectionDeleter e = CollectionDeleter
    { deleteCollectionImpl :: Eff e (Either Failure ())
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle CollectionDeleter

instance (e <: es) => OneWayCoercible (CollectionDeleter e) (CollectionDeleter es) where
    oneWayCoercibleImpl = gOneWayCoercible

{- | Delete every article and every link of the bound collection, which only the owner’s bearer permits.
Every bearer of the collection is denied from then on like an unknown one, so a repeated deletion is a denial too.
-}
deleteCollection :: (e <: es) => CollectionDeleter e -> Eff es (Either Failure ())
deleteCollection = deleteCollectionImpl . mapHandle
