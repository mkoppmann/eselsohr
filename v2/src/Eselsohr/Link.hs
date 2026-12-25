{- |
Module      : Eselsohr.Link
Description : Requests for new links and the grants that they propose

A t'LinkRequest' is what a holder may choose for a new link: its permissions, its t'LinkScope', and its t'Lifetime' in whole days, which 'mkLifetime' limits to 100 years of 365 days.
It names neither the collection nor the parent, because both follow from the link that the holder presents.

'proposeChild' completes the request to the t'GrantSnapshot' of a child, which gets its parent, collection, and depth from the acting grant.
A lifetime that would pass the deadline of the acting grant ends at this deadline.
Permissions and scope stay as requested, and the function checks nothing, so the operation policy has to decide about the proposed child before anyone stores it.

> Right lifetime = mkLifetime 7
> request = LinkRequest (Set.singleton ReadArticles) (LinkToArticle article) lifetime
> decide instant chain (IssueChild (proposeChild instant acting identifier request))
-}
module Eselsohr.Link
    ( -- * Requests
      LinkRequest (..)
    , LinkScope (..)
    , Lifetime
    , LifetimeError (..)
    , mkLifetime

      -- * Proposed grants
    , proposeChild
    ) where

import Data.Time (UTCTime, addUTCTime, nominalDay)
import Eselsohr.Capability (GrantSnapshot (..), Permissions, Scope (..), scopeCollection)
import Eselsohr.Id (ArticleId, CapabilityId)

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

data LinkRequest = LinkRequest
    { requestedPermissions :: Permissions
    , requestedScope :: LinkScope
    , requestedLifetime :: Lifetime
    }
    deriving stock (Eq, Show)

-- | The part of the presenting link’s collection that a new link reaches.
data LinkScope = LinkToCollection | LinkToArticle ArticleId
    deriving stock (Eq, Show)

-- | A number of whole days.
newtype Lifetime = Lifetime Integer
    deriving stock (Eq, Show)

data LifetimeError = InvalidLifetime
    deriving stock (Eq, Show)

-- | A lifetime of 1 to 36,500 days, so that the year of a deadline keeps four digits.
mkLifetime :: Integer -> Either LifetimeError Lifetime
mkLifetime days
    | days >= 1 && days <= 36500 = Right (Lifetime days)
    | otherwise = Left InvalidLifetime

------------------------------------------------------------------------
-- Proposed grants
------------------------------------------------------------------------

-- | The child that a request at the given time proposes below the acting grant, with a fresh identifier from the caller.
proposeChild :: UTCTime -> GrantSnapshot -> CapabilityId -> LinkRequest -> GrantSnapshot
proposeChild instant acting identifier (LinkRequest permissions scope (Lifetime days)) =
    GrantSnapshot
        { grantId = identifier
        , grantParentId = Just (grantId acting)
        , grantScope = case scope of
            LinkToCollection -> WholeCollection collection
            LinkToArticle article -> OneArticle collection article
        , grantPermissions = permissions
        , grantExpiresAt = Just (maybe requestedEnd (min requestedEnd) (grantExpiresAt acting))
        , grantDepth = grantDepth acting + 1
        }
  where
    collection = scopeCollection (grantScope acting)
    requestedEnd = addUTCTime (fromInteger days * nominalDay) instant
