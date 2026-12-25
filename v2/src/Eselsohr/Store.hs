{-# LANGUAGE DerivingVia #-}

{- |
Module      : Eselsohr.Store
Description : Capabilities to read and change articles for one presented bearer

With an t'ArticleReader' application code reads articles, with an t'ArticleWriter' it changes them, and with a t'GrantReader' it learns what the bound grant permits.
All three are values bound to one presented bearer, and a function can use only those that its caller passes to it.
Each operation is one complete protected operation, which authenticates the bearer, checks current authority, and runs in one transaction.
Application code names no collection, connection, path, or clock, and this module provides no way to bind a bearer.
Holding a capability proves no current authority, because the bound bearer determines what each operation may do.
Code that receives only an t'ArticleReader' and a t'GrantReader' cannot change articles, whatever their bearer permits.
The type parameter is the scope of the computation that a capability was made for, which keeps cooperating code without unrestricted IO from returning or storing the capability beyond it.

'readArticle' returns one article of the bound collection, or 'Nothing' if it doesn’t exist.
'listArticles' returns one page of the unread or of all articles, which requires a grant for the whole collection.
"Eselsohr.Listing" describes this t'Listing', the t'View' that selects it, and the t'Focus' that makes it depend on an article.
'addArticle' adds a validated URL and title to the bound collection, unless it is full or already stores the URL.
Its t'AddResult' names a stored URL only to a grant with ReadArticles; an add-only holder receives the same result for a new and a stored URL, and one result tells it nothing else about the collection than whether it is full.
Many additions can tell it more: how many places are free, roughly how many articles there are, and at the last free place which URLs are stored.
'changeTitle' and 'changeReadState' take the t'Revision' the caller last read and return the stored article with its resulting revision.
'deleteArticle' takes no revision and returns the same result whether or not the article existed; it also removes the grants scoped to the article, so a bearer limited to it is denied from then on.
Results pair each article with its stored revision as t'Revised', outside the article value.
'describeGrant' returns a t'GrantView' of what the bound grant permits: its permissions, its scope, and its expiration, if any, and nothing about its identity, ancestors, or issuer.
It requires no permission, only a valid grant, so a holder can learn which forms to offer before attempting an operation.
A submitted revision is untrusted concurrency metadata: it is compared with storage only after authorization, and any mismatch is a conflict, even if the edit would change nothing.

> retitle :: (e1 <: es, e2 <: es) => ArticleReader e1 -> ArticleWriter e2 -> ArticleId -> Title -> Eff es (Maybe (Either EditFailure (Revised Article)))
> retitle reader writer identifier title = do
>     stored <- readArticle reader identifier
>     case stored of
>         Right (Just (Revised _ current)) -> Just <$> changeTitle writer identifier title current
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
    , describeGrant

      -- * Reading articles
    , ArticleReader (..)
    , readArticle
    , listArticles

      -- * Writing articles
    , ArticleWriter (..)
    , AddResult (..)
    , addArticle
    , changeTitle
    , changeReadState
    , deleteArticle
    ) where

import Bluefin.Compound (Generic, Handle, OneWayCoercible (..), OneWayCoercibleHandle (..), gOneWayCoercible, mapHandle)
import Bluefin.Eff (Eff, type (<:))
import Data.Time (UTCTime)
import Eselsohr.Article (Article, ArticleState, Title)
import Eselsohr.Capability (Permissions, Scope)
import Eselsohr.Id (ArticleId)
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
    { describeGrantImpl :: Eff e (Either Failure GrantView)
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle GrantReader

instance (e <: es) => OneWayCoercible (GrantReader e) (GrantReader es) where
    oneWayCoercibleImpl = gOneWayCoercible

-- | What a presented grant permits, without its identifier, parent, depth, or petname.
data GrantView = GrantView
    { viewPermissions :: Permissions
    , viewScope :: Scope
    , viewExpiresAt :: Maybe UTCTime
    }
    deriving stock (Eq, Show)

-- | Describe the bound grant.
describeGrant :: (e <: es) => GrantReader e -> Eff es (Either Failure GrantView)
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
    { addArticleImpl :: WebUrl -> Title -> Eff e (Either Failure AddResult)
    , changeTitleImpl :: ArticleId -> Title -> Revision -> Eff e (Either EditFailure (Revised Article))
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

-- | Add an article with a URL and title, unless the collection is full or already stores the URL.
addArticle :: (e <: es) => ArticleWriter e -> WebUrl -> Title -> Eff es (Either Failure AddResult)
addArticle = addArticleImpl . mapHandle

-- | Change the title of an article read at the expected revision.
changeTitle :: (e <: es) => ArticleWriter e -> ArticleId -> Title -> Revision -> Eff es (Either EditFailure (Revised Article))
changeTitle = changeTitleImpl . mapHandle

-- | Change the read state of an article read at the expected revision.
changeReadState :: (e <: es) => ArticleWriter e -> ArticleId -> ArticleState -> Revision -> Eff es (Either EditFailure (Revised Article))
changeReadState = changeReadStateImpl . mapHandle

-- | Delete an article, if it still exists, and the grants scoped to it.
deleteArticle :: (e <: es) => ArticleWriter e -> ArticleId -> Eff es (Either Failure ())
deleteArticle = deleteArticleImpl . mapHandle
