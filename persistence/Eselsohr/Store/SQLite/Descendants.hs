{- |
Module      : Eselsohr.Store.SQLite.Descendants
Description : Protected listing and revocation of the links below the presented grant

'listLinks' describes the links below the presented grant, including expired ones, and never returns a bearer or a hash.
The query selects only these links, and 'inspectBelow' then lets the operation policy decide about each of them with its whole path.
A query that also selected another grant would therefore fail the list instead of revealing this grant.
A link that is malformed, or that permits more than its parent, fails the whole list as corruption instead of being left out.

The presented grant can read the article of a link below it exactly if it can read everything in its own scope, and otherwise the query returns no titles.
The policy knows nothing about titles, so whether they appear depends only on the query and the check before it.

The order in which their rows were inserted says which links are newer, since no time is stored for them.
Links with the same parent are listed from the newest to the oldest.

'revokeLink' deletes one of these links, and the schema deletes everything below it.
The policy decides with the path of the link that the same transaction loads.
A link that no longer exists gives the same result as one that was revoked, so that a repeated request doesn’t look like a denial.
-}
module Eselsohr.Store.SQLite.Descendants
    ( -- * Listing links
      listLinks

      -- * Revoking links
    , revokeLink
    ) where

import Control.Monad (zipWithM)
import Data.Bifunctor (first)
import Data.Either (isRight)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Eselsohr.Authorization (Operation (..), decide, inspectBelow)
import Eselsohr.Capability
import Eselsohr.Id (CapabilityId)
import Eselsohr.SQLite (FromRow (..), Only (..), column)
import Eselsohr.Store (GrantSummary (..), LinkList (..), LinkTarget (..), ListedLink (..), summarize)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Internal.Authority (Authorized, Holder, authorizeChain, authorizeRevocation, followedBy, runReadTransaction, runWriteTransaction)
import Eselsohr.Store.SQLite.Internal.GrantRows (grantColumns)
import Eselsohr.Store.SQLite.Internal.Transaction

------------------------------------------------------------------------
-- Listing links
------------------------------------------------------------------------

type role InspectionRequest nominal

-- | The checked chain of the presented grant, and whether it may read the articles that the links below it reach.
data InspectionRequest tx = InspectionRequest ValidChain Bool

-- | A grant, and the title of its article if this may be read.
data LinkRow = LinkRow GrantRow (Maybe Text)

instance FromRow LinkRow where
    fromRow = LinkRow <$> fromRow <*> column

listLinks :: Holder -> IO (Either StoreError LinkList)
listLinks holder =
    (>>= uncurry describeLinks) <$> runReadTransaction holder (checkInspection `followedBy` selectLinks)

checkInspection :: Authorized ReadMode tx (InspectionRequest tx)
checkInspection = request <$> authorizeChain InspectDescendants
  where
    request chain = InspectionRequest chain (isRight (decide chain (readScope chain)))
    readScope = ReadArticlesIn . grantScope . NonEmpty.head . chainGrants

-- | SQLite never reorders a CROSS JOIN, while it would otherwise walk through all grants of the collection, whose number a holder could then estimate from the time.
selectLinks :: InspectionRequest tx -> ReadTx tx (ValidChain, [LinkRow])
selectLinks (InspectionRequest chain mayRead) = do
    let presented = toCapabilityBytes (grantId (NonEmpty.head (chainGrants chain)))
    rows <- query statement (presented, mayRead)
    pure (chain, rows)
  where
    statement =
        "WITH RECURSIVE below (link) AS (SELECT id FROM capability WHERE parent_id = ? UNION SELECT id FROM below JOIN capability ON parent_id = link)"
            <> (" SELECT " <> grantColumns <> ", CASE WHEN ? THEN (SELECT title FROM article WHERE article.id = scope_article_id) END")
            <> " FROM below CROSS JOIN capability ON id = link"
            <> " ORDER BY capability.rowid DESC"

describeLinks :: ValidChain -> [LinkRow] -> Either StoreError LinkList
describeLinks chain rows = do
    links <- corrupt (zipWithM describeLink [0 ..] rows)
    trees <- corrupt (inspectBelow chain fst links)
    pure (LinkList (chainCheckedAt chain) (map (fmap snd) trees))
  where
    corrupt = first (const StoreCorrupt)

describeLink :: Int -> LinkRow -> Either CodecError (GrantSnapshot, ListedLink)
describeLink rank (LinkRow row title) = do
    StoredGrant grant _ petname <- fromGrantRow row
    name <- traverse fromLinkNameText petname
    target <- case grantScope grant of
        WholeCollection -> pure EveryArticle
        OneArticle _ -> SingleArticle <$> traverse fromTitleText title
    deadline <- maybe (Left InvalidValue) Right (grantExpiresAt grant)
    pure
        ( grant
        , ListedLink
            { linkId = grantId grant
            , linkName = name
            , linkPermissions = summaryPermissions (summarize grant)
            , linkTarget = target
            , linkExpiresAt = deadline
            , linkOneTime = grantOneTime grant
            , linkAdditionsLeft = grantAdditionsLeft grant
            , linkRank = rank
            }
        )

------------------------------------------------------------------------
-- Revoking links
------------------------------------------------------------------------

type role RevocationRequest nominal
newtype RevocationRequest tx = RevocationRequest CapabilityId

revokeLink :: Holder -> CapabilityId -> IO (Either StoreError ())
revokeLink holder target =
    runWriteTransaction holder $ checkRevocation target `followedBy` mapM_ removeLink

checkRevocation :: CapabilityId -> Authorized WriteMode tx (Maybe (RevocationRequest tx))
checkRevocation target = (RevocationRequest target <$) <$> authorizeRevocation target

-- | The schema deletes everything below the link.
removeLink :: RevocationRequest tx -> WriteTx tx ()
removeLink (RevocationRequest target) =
    execute "DELETE FROM capability WHERE id = ?" (Only (toCapabilityBytes target))
