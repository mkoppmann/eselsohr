{-# LANGUAGE DerivingVia #-}

{- |
Module      : Eselsohr.Store
Description : Capabilities to read and change articles, to issue, list, and revoke links, and to delete the collection for one presented bearer

With an t'ArticleReader' application code reads articles, with an t'ArticleWriter' it changes them, with a t'GrantReader' it learns what the bound grant permits, with a t'LinkIssuer' it issues links below this grant, with a t'LinkInspector' it lists the links below it, with a t'LinkRevoker' it revokes them, and with a t'CollectionDeleter' it deletes the whole collection.
All of them are values bound to one presented bearer, and a function can use only those that its caller passes to it.
Each operation is one complete protected operation, which authenticates the bearer, checks current authority, and runs in one transaction.
Application code names no collection, connection, path, or clock, and this module provides no way to bind a bearer.
Holding a capability proves no current authority, because the bound bearer determines what each operation may do.
Code that receives only an t'ArticleReader' and a t'GrantReader' can neither change articles, nor issue, list, or revoke links, nor delete the collection, whatever their bearer permits.
The type parameter is the scope of the computation that a capability was made for, which keeps cooperating code without unrestricted IO from returning or storing the capability beyond it.

'readArticle' returns one article of the bound collection, or 'Nothing' if it doesn’t exist.
'listArticles' returns one page of the unread or of all articles within the limits of a t'View', which requires a grant for the whole collection.
"Eselsohr.Listing" describes this t'Listing', the t'View' that selects it, and the t'Focus' that makes it depend on an article.
'addArticle' adds a validated URL and title to the bound collection, unless it is full or already stores the URL.
Its t'AddResult' names a stored URL only to a grant with ReadArticles; an add-only holder receives the same result for a new and a stored URL, and one result tells it nothing else about the collection than whether it is full.
Many additions can tell it more: how many places are free, roughly how many articles there are, and at the last free place which URLs are stored.
'previewAddition' tells what 'addArticle' would return for a URL without adding anything, so that a caller can find out before slow work such as a fetch, and its result names a stored URL to the same grants.
It authorizes nothing, because the later addition checks everything again and can return something else, also because it has to write.
'editArticle' and 'changeReadState' take the t'Revision' the caller last read and return the stored article with its resulting revision.
The first changes the title, the tags, or both, each with a permission of its own, and either applies every t'Change' or none.
'deleteArticle' takes no revision and returns the same result whether or not the article existed; it also removes the grants scoped to the article, so a bearer limited to it is denied from then on.
Results pair each article with its stored revision as t'Revised', outside the article value.
'describeGrant' returns a t'DescribedGrant' with a t'GrantView' of what the bound grant permits: its effective permissions, its scope, its expiration, if any, and the permissions that a link below it can have, and nothing about its identity, ancestors, or issuer, or its name.
It requires no permission, only a valid grant, so a holder can learn which forms to offer before attempting an operation.
Every result with a deadline also contains the time of its transaction, so that a caller without a clock can tell how much time is left.
'issueLink' requires Delegate and stores a new link with the permissions, scope, lifetime, and name of a t'LinkRequest'.
It denies permissions and a scope beyond the bound grant, while a lifetime beyond its deadline ends there.
Only its t'IssuedLink' contains the new bearer, so a caller that loses it can’t get it again.
'listLinks' requires InspectLinks and returns the links below the bound grant as trees, each link with those issued below it, and the time at which they were read.
A t'ListedLink' contains the name of its link but no bearer, and nothing in a t'LinkList' describes the bound grant or any grant beside or above it.
A link to one article is listed with the title of this article if the bound grant may read it, and never with the identifier of the article.
'revokeLink' requires RevokeLinks and ends a link below the bound grant and every link below that one.
It gives the same result if the link no longer exists, and denies every other link, including the bound one.
An operation that was authorized before may still finish, and nothing takes back what a holder has read.
'deleteCollection' deletes every article and every link of the bound collection, which only the owner’s bearer permits.
Every bearer of the collection, including this one, is denied from then on like an unknown one, so a repeated deletion is a denial too.
A submitted revision is untrusted concurrency metadata: it is compared with storage only after authorization, and any mismatch is a conflict, even if the edit would change nothing.

> retitle :: (e1 <: es, e2 <: es) => ArticleReader e1 -> ArticleWriter e2 -> ArticleId -> Title -> Eff es (Maybe (Either EditFailure (Revised Article)))
> retitle reader writer identifier title = do
>     stored <- readArticle reader identifier
>     case stored of
>         Right (Just (Revised _ current)) -> Just <$> editArticle writer identifier (NewTitle title :| []) current
>         _ -> pure Nothing

Every operation can fail with a t'Failure', either a denial or a t'StoreFault', which reports contention, corruption, or unavailable storage and is never a denial.
A revision-checked edit can also fail for the reasons in t'EditFailure'.
No failure value contains submitted or stored data.
-}
module Eselsohr.Store
    ( -- * Revisions
      Revision (..)
    , Revised (..)

      -- * Failures
    , StoreFault (..)
    , Failure (..)
    , EditFailure (..)

      -- * Describing grants
    , GrantReader (..)
    , GrantView (..)
    , DescribedGrant (..)
    , grantView
    , describeGrant

      -- * Reading articles
    , ArticleReader (..)
    , readArticle
    , listArticles

      -- * Writing articles
    , ArticleWriter (..)
    , AddResult (..)
    , previewAddition
    , addArticle
    , editArticle
    , changeReadState
    , deleteArticle

      -- * Issuing links
    , LinkIssuer (..)
    , IssueResult (..)
    , IssuedLink (..)
    , issueLink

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
import Eselsohr.Article (Article, ArticleState, Change, Title)
import Eselsohr.Capability (GrantSnapshot (..), Permissions, Scope, effectivePermissions, issuablePermissions)
import Eselsohr.Id (ArticleId, CapabilityId)
import Eselsohr.Link (LinkName, LinkRequest)
import Eselsohr.Listing (Focus, Listing, View)
import Eselsohr.WebUrl (WebUrl)

------------------------------------------------------------------------
-- Revisions
------------------------------------------------------------------------

-- | A stored revision as read from the Store; the Store checks its range after authorization.
newtype Revision = Revision Integer
    deriving stock (Eq, Ord, Show)

-- | A stored value with the revision it was read or written at.
data Revised a = Revised
    { revisedValue :: a
    , revision :: Revision
    }
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- Failures
------------------------------------------------------------------------

-- | Storage failures: 'Busy' is retryable contention, and the others need the operator.
data StoreFault = Busy | Corrupt | Unavailable
    deriving stock (Eq, Show)

-- | Why any operation can fail: the bound bearer doesn’t permit it, or its collection can’t be used.
data Failure = Denied | Fault StoreFault
    deriving stock (Eq, Show)

-- | Why an edit at an expected revision can fail.
data EditFailure
    = OperationFailed Failure
    | EditNotFound
    | EditConflict
    | EditInvalidRevision
    | EditRevisionExhausted
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- Describing grants
------------------------------------------------------------------------

-- | The authority to describe the bound grant.
newtype GrantReader e = GrantReader
    { describeGrantImpl :: Eff e (Either Failure DescribedGrant)
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle GrantReader

instance (e <: es) => OneWayCoercible (GrantReader e) (GrantReader es) where
    oneWayCoercibleImpl = gOneWayCoercible

-- | What a grant permits, without its identifier, parent, depth, or petname.
data GrantView = GrantView
    { viewPermissions :: Permissions
    -- ^ Without the permissions about links if the grant can’t have any below it, so it contains Delegate exactly if it can issue one.
    , viewScope :: Scope
    , viewExpiresAt :: Maybe UTCTime
    -- ^ Only the owner’s grant has none.
    , viewIssuable :: Permissions
    -- ^ The permissions that a link below this grant can have, without those about links if it can’t have any below it.
    }
    deriving stock (Eq, Show)

grantView :: GrantSnapshot -> GrantView
grantView grant = GrantView (effectivePermissions grant) (grantScope grant) (grantExpiresAt grant) (issuablePermissions grant)

-- | What the bound grant permits, as of the time at which it was read.
data DescribedGrant = DescribedGrant
    { describedAt :: UTCTime
    -- ^ The time of the transaction, which was before the expiration.
    , describedGrant :: GrantView
    }
    deriving stock (Eq, Show)

-- | Describe the bound grant.
describeGrant :: (e <: es) => GrantReader e -> Eff es (Either Failure DescribedGrant)
describeGrant = describeGrantImpl . mapHandle

------------------------------------------------------------------------
-- Reading articles
------------------------------------------------------------------------

-- | The authority to read articles of the bound collection.
data ArticleReader e = ArticleReader
    { readArticleImpl :: ArticleId -> Eff e (Either Failure (Maybe (Revised Article)))
    , listArticlesImpl :: View -> Maybe Focus -> Eff e (Either Failure (Listing (Revised Article)))
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle ArticleReader

instance (e <: es) => OneWayCoercible (ArticleReader e) (ArticleReader es) where
    oneWayCoercibleImpl = gOneWayCoercible

-- | Read an article with its stored revision, if it exists.
readArticle :: (e <: es) => ArticleReader e -> ArticleId -> Eff es (Either Failure (Maybe (Revised Article)))
readArticle = readArticleImpl . mapHandle

-- | List the page of a view, with the stored revision of each article.
listArticles :: (e <: es) => ArticleReader e -> View -> Maybe Focus -> Eff es (Either Failure (Listing (Revised Article)))
listArticles = listArticlesImpl . mapHandle

------------------------------------------------------------------------
-- Writing articles
------------------------------------------------------------------------

-- | The authority to change articles of the bound collection.
data ArticleWriter e = ArticleWriter
    { previewAdditionImpl :: WebUrl -> Eff e (Either Failure AddResult)
    , addArticleImpl :: WebUrl -> Title -> Eff e (Either Failure AddResult)
    , editArticleImpl :: ArticleId -> NonEmpty Change -> Revision -> Eff e (Either EditFailure (Revised Article))
    , changeReadStateImpl :: ArticleId -> ArticleState -> Revision -> Eff e (Either EditFailure (Revised Article))
    , deleteArticleImpl :: ArticleId -> Eff e (Either Failure ())
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle ArticleWriter

instance (e <: es) => OneWayCoercible (ArticleWriter e) (ArticleWriter es) where
    oneWayCoercibleImpl = gOneWayCoercible

-- | What an addition tells its caller, which for a stored URL depends on whether the bound grant has ReadArticles.
data AddResult
    = -- | The article was added or, for a grant without ReadArticles, the collection may already have stored its URL.
      Accepted
    | -- | The collection already stored the URL, so nothing was added; only a grant with ReadArticles receives this.
      AlreadyStored
    | -- | The collection has as many articles as the operator allows, or more, so nothing was added, whether it stores the URL or not.
      CollectionFull
    deriving stock (Eq, Show)

-- | The result that 'addArticle' would have now for a URL, without adding anything.
previewAddition :: (e <: es) => ArticleWriter e -> WebUrl -> Eff es (Either Failure AddResult)
previewAddition = previewAdditionImpl . mapHandle

-- | Add an article with a URL and title, unless the collection is full or already stores the URL.
addArticle :: (e <: es) => ArticleWriter e -> WebUrl -> Title -> Eff es (Either Failure AddResult)
addArticle = addArticleImpl . mapHandle

-- | Change the title, the tags, or both of an article read at the expected revision.
editArticle :: (e <: es) => ArticleWriter e -> ArticleId -> NonEmpty Change -> Revision -> Eff es (Either EditFailure (Revised Article))
editArticle = editArticleImpl . mapHandle

-- | Change the read state of an article read at the expected revision.
changeReadState :: (e <: es) => ArticleWriter e -> ArticleId -> ArticleState -> Revision -> Eff es (Either EditFailure (Revised Article))
changeReadState = changeReadStateImpl . mapHandle

-- | Delete an article, if it still exists, and the grants scoped to it.
deleteArticle :: (e <: es) => ArticleWriter e -> ArticleId -> Eff es (Either Failure ())
deleteArticle = deleteArticleImpl . mapHandle

------------------------------------------------------------------------
-- Issuing links
------------------------------------------------------------------------

-- | The authority to issue links below the bound grant.
newtype LinkIssuer e = LinkIssuer
    { issueLinkImpl :: LinkRequest -> Eff e (Either Failure IssueResult)
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle LinkIssuer

instance (e <: es) => OneWayCoercible (LinkIssuer e) (LinkIssuer es) where
    oneWayCoercibleImpl = gOneWayCoercible

-- | What an authorized request for a link led to; only the first case stored one.
data IssueResult
    = Issued IssuedLink
    | -- | The link was to be limited to an article that the collection doesn’t store, which a holder learns even without ReadArticles.
      ArticleMissing
    | -- | The collection has reached the limit of links for the bound grant.
      LinkLimitReached
    deriving stock (Eq)

-- | A new link, whose bearer isn’t stored and which has no text representation, so that nothing shows it by accident.
data IssuedLink = IssuedLink
    { issuedBearer :: Text
    , issuedAt :: UTCTime
    -- ^ The time from which the deadline was computed, in whole microseconds like the deadline itself.
    , issuedGrant :: GrantView
    -- ^ What the link permits, with its deadline, which can be earlier than requested, but not its name.
    }
    deriving stock (Eq)

-- | Issue a link below the bound grant.
issueLink :: (e <: es) => LinkIssuer e -> LinkRequest -> Eff es (Either Failure IssueResult)
issueLink = issueLinkImpl . mapHandle

------------------------------------------------------------------------
-- Listing links
------------------------------------------------------------------------

-- | The authority to list the links below the bound grant.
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
    -- ^ The links issued with the bound grant itself, each above those issued below it, and the newest first.
    }
    deriving stock (Eq, Show)

-- | What a link permits, and the name that its issuer gave it.
data ListedLink = ListedLink
    { linkId :: CapabilityId
    , linkName :: Maybe LinkName
    , linkPermissions :: Permissions
    , linkTarget :: LinkTarget
    , linkExpiresAt :: UTCTime
    }
    deriving stock (Eq, Show)

-- | The part of the collection that a link reaches.
data LinkTarget
    = EveryArticle
    | -- | One article, with its title if the bound grant may read it.
      SingleArticle (Maybe Title)
    deriving stock (Eq, Show)

-- | List the links below the bound grant, including expired ones.
listLinks :: (e <: es) => LinkInspector e -> Eff es (Either Failure LinkList)
listLinks = listLinksImpl . mapHandle

------------------------------------------------------------------------
-- Revoking links
------------------------------------------------------------------------

-- | The authority to revoke the links below the bound grant.
newtype LinkRevoker e = LinkRevoker
    { revokeLinkImpl :: CapabilityId -> Eff e (Either Failure ())
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle LinkRevoker

instance (e <: es) => OneWayCoercible (LinkRevoker e) (LinkRevoker es) where
    oneWayCoercibleImpl = gOneWayCoercible

-- | Revoke a link below the bound grant, if it still exists, and every link below that one.
revokeLink :: (e <: es) => LinkRevoker e -> CapabilityId -> Eff es (Either Failure ())
revokeLink = revokeLinkImpl . mapHandle

------------------------------------------------------------------------
-- Deleting the collection
------------------------------------------------------------------------

-- | The authority to delete the bound collection.
newtype CollectionDeleter e = CollectionDeleter
    { deleteCollectionImpl :: Eff e (Either Failure ())
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle CollectionDeleter

instance (e <: es) => OneWayCoercible (CollectionDeleter e) (CollectionDeleter es) where
    oneWayCoercibleImpl = gOneWayCoercible

-- | Delete every article and every link of the bound collection, including the bound one.
deleteCollection :: (e <: es) => CollectionDeleter e -> Eff es (Either Failure ())
deleteCollection = deleteCollectionImpl . mapHandle
