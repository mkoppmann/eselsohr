{- |
Module      : Eselsohr.Store.SQLite.Descendants
Description : Protected listing of the links below the presented grant

'listLinks' returns what the links below the presented grant permit, including expired ones, and never a bearer or a hash.

In one read transaction, 'checkInspection' authorizes the inspection before any link is loaded, and decides whether the titles of articles may be read.
'selectLinks' then collects the children of the presented grant and theirs in turn, so it selects no other grant.
The presented grant can read the article of a link below it exactly if it can read everything in its own scope, and otherwise the query returns no titles.

After the transaction has ended, 'inspectBelow' lets the operation policy decide about each of these links with its whole path.
A query that also selected another grant would therefore fail the list instead of revealing this grant.
The policy knows nothing about titles, so whether they appear depends only on the query and the check before it.
A link that is malformed, or that permits more than its parent, fails the whole list as corruption instead of being left out.

Links with the same parent are listed from the newest to the oldest, by the order in which their rows were inserted, since no time is stored for them.
-}
module Eselsohr.Store.SQLite.Descendants (listLinks) where

import Data.Bifunctor (first)
import Data.Either (isRight)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection, (:.) (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Authorization (Operation (..), decide, inspectBelow)
import Eselsohr.Capability
import Eselsohr.Id (CollectionId)
import Eselsohr.Store (GrantView (..), LinkList (..), LinkTarget (..), ListedLink (..), grantView)
import Eselsohr.Store.SQLite.Bearer (Bearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Internal.Authority (authorizeChain)
import Eselsohr.Store.SQLite.Internal.Transaction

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
    let reading = ReadArticlesIn (grantScope (NonEmpty.head (chainGrants chain)))
    pure (InspectionRequest chain (isRight (decide (chainCheckedAt chain) chain reading)))

{- | Select the rows of all links below the grant of the checked request, which 'listLinks' validates after the transaction.
SQLite never reorders a CROSS JOIN, while it would otherwise walk through all grants of the collection, whose number a holder could then estimate from the time.
-}
selectLinks :: InspectionRequest tx -> ReadTx tx (ValidChain, [LinkRow])
selectLinks (InspectionRequest chain mayRead) = do
    TxContext connection _ _ <- askContext
    identifier <- decoded (toCapabilityBytes (grantId (NonEmpty.head (chainGrants chain))))
    rows <- liftTxIO (SQL.query connection "WITH RECURSIVE below (id) AS (SELECT id FROM capability WHERE parent_id = ? UNION SELECT child.id FROM below JOIN capability AS child ON child.parent_id = below.id) SELECT link.id, token_hash, parent_id, scope_article_id, expires_at, depth, petname, (SELECT group_concat(permission, ' ') FROM capability_permission WHERE capability_id = link.id), CASE WHEN ? THEN (SELECT title FROM article WHERE article.id = scope_article_id) END FROM below CROSS JOIN capability AS link ON link.id = below.id ORDER BY link.rowid DESC" (identifier, mayRead))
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
    pure (grant, ListedLink (grantId grant) name (viewPermissions (grantView grant)) target deadline)
