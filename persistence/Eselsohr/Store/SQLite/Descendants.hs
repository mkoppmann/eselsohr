{- |
Module      : Eselsohr.Store.SQLite.Descendants
Description : Protected listing and revocation of the links below the presented grant

'listLinks' describes the links below the presented grant, including expired ones, and never returns a bearer or a hash.
The query selects only these links, and 'inspectBelow' then lets the operation policy decide about each of them with its whole path.
A query that also selected another grant would therefore fail the list instead of revealing this grant.
A link that is malformed, or that permits more than its parent, fails the whole list as corruption instead of being left out.

The presented grant can read the article of a link below it exactly if it can read everything in its own scope, and otherwise the query returns no titles.
The policy knows nothing about titles, so whether they appear depends only on the query and the check before it.

Links with the same parent are listed from the newest to the oldest, by the order in which their rows were inserted, since no time is stored for them.

'revokeLink' deletes one of these links, and the schema deletes everything below it.
The policy decides with the path of the link that the same transaction loads.
A link that no longer exists gives the same result as one that was revoked, so that a repeated request doesn’t look like a denial.
-}
module Eselsohr.Store.SQLite.Descendants
    ( -- * Listing links
      listLinks

      -- * Revoking links
    , revokeLink
    , checkRevocation
    , removeLink
    ) where

import Data.Bifunctor (first)
import Data.Either (isRight)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection, Only (..), (:.) (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Authorization (Operation (..), decide, inspectBelow)
import Eselsohr.Capability
import Eselsohr.Id (CapabilityId, CollectionId)
import Eselsohr.Store (GrantSummary (..), LinkList (..), LinkTarget (..), ListedLink (..), summarize)
import Eselsohr.Store.SQLite.Bearer (Bearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Internal.Authority (authorizeChain, authorizeRevocation)
import Eselsohr.Store.SQLite.Internal.Transaction

------------------------------------------------------------------------
-- Listing links
------------------------------------------------------------------------

type role InspectionRequest nominal

-- | The checked chain of the presented grant, and whether it may read the articles that the links below it reach.
data InspectionRequest tx = InspectionRequest ValidChain Bool

-- | A grant with its permissions, separated by single spaces, and the title of its article if this may be read.
type LinkRow = GrantRow :. (Maybe Text, Maybe Text)

listLinks :: Connection -> Bearer -> IO UTCTime -> IO (Either StoreError LinkList)
listLinks connection bearer clock =
    (>>= uncurry describeLinks) <$> runReadTransaction connection bearer clock (checkInspection >>= selectLinks)

checkInspection :: ReadTx tx (InspectionRequest tx)
checkInspection = do
    chain <- authorizeChain InspectDescendants
    let readScope = ReadArticlesIn (grantScope (NonEmpty.head (chainGrants chain)))
    pure (InspectionRequest chain (isRight (decide (chainCheckedAt chain) chain readScope)))

-- | SQLite never reorders a CROSS JOIN, while it would otherwise walk through all grants of the collection, whose number a holder could then estimate from the time.
selectLinks :: InspectionRequest tx -> ReadTx tx (ValidChain, [LinkRow])
selectLinks (InspectionRequest chain mayRead) = do
    identifier <- decoded (toCapabilityBytes (grantId (NonEmpty.head (chainGrants chain))))
    rows <- reading $ \connection -> SQL.query connection "WITH RECURSIVE below (id) AS (SELECT id FROM capability WHERE parent_id = ? UNION SELECT child.id FROM below JOIN capability AS child ON child.parent_id = below.id) SELECT link.id, token_hash, parent_id, scope_article_id, expires_at, depth, petname, one_time, additions_left, (SELECT group_concat(permission, ' ') FROM capability_permission WHERE capability_id = link.id), CASE WHEN ? THEN (SELECT title FROM article WHERE article.id = scope_article_id) END FROM below CROSS JOIN capability AS link ON link.id = below.id ORDER BY link.rowid DESC" (identifier, mayRead)
    pure (chain, rows)

describeLinks :: ValidChain -> [LinkRow] -> Either StoreError LinkList
describeLinks chain rows = do
    links <- corrupt (traverse (describeLink collection) rows)
    trees <- corrupt (inspectBelow chain fst links)
    pure (LinkList (chainCheckedAt chain) (map (fmap snd) trees))
  where
    collection = scopeCollection (grantScope (NonEmpty.head (chainGrants chain)))
    corrupt = first (const StoreCorrupt)

describeLink :: CollectionId -> LinkRow -> Either CodecError (GrantSnapshot, ListedLink)
describeLink collection (row :. (permissions, title)) = do
    StoredGrant grant _ petname <- fromGrantRows collection row [PermissionRow (rowGrantId row) permission | permission <- foldMap (Text.splitOn " ") permissions]
    name <- traverse fromLinkNameText petname
    target <- case grantScope grant of
        WholeCollection _ -> pure EveryArticle
        OneArticle _ _ -> SingleArticle <$> traverse fromTitleText title
    deadline <- maybe (Left InvalidValue) Right (grantExpiresAt grant)
    pure (grant, ListedLink (grantId grant) name (summaryPermissions (summarize grant)) target deadline (grantOneTime grant) (grantAdditionsLeft grant))

------------------------------------------------------------------------
-- Revoking links
------------------------------------------------------------------------

type role RevocationRequest nominal
newtype RevocationRequest tx = RevocationRequest CapabilityId

revokeLink :: Connection -> Bearer -> IO UTCTime -> CapabilityId -> IO (Either StoreError ())
revokeLink connection bearer clock target =
    runWriteTransaction connection bearer clock $ checkRevocation target >>= mapM_ removeLink

checkRevocation :: CapabilityId -> WriteTx tx (Maybe (RevocationRequest tx))
checkRevocation = fmap (fmap (RevocationRequest . grantId)) . authorizeRevocation

-- | The schema deletes everything below the link.
removeLink :: RevocationRequest tx -> WriteTx tx ()
removeLink (RevocationRequest target) = do
    identifier <- decoded (toCapabilityBytes target)
    writing $ \connection -> SQL.execute connection "DELETE FROM capability WHERE id = ?" (Only identifier)
