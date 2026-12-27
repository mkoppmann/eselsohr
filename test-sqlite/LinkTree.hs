{- |
Module      : LinkTree
Description : A stored tree of links and operations on it

'grantTree' has every kind of scope and permission, names, and expired links.
Its grants have numbers from 1, the owner’s, to 7, from which 'identifierOf' and 'bearerOf' compute the identifiers and the bearers, also those of links that 'grantBelow' adds.
-}
module LinkTree
    ( -- * The tree
      grantTree
    , grantBelow
    , atDepth
    , treeWith
    , inState
    , isNumber
    , identifierOf
    , bearerOf
    , everyPermission
    , named
    , otherArticle
    , otherIdentifier
    , instant
    , later

      -- * Stored trees
    , withTree
    , withTreeFile
    , withGrants
    , storedGrants

      -- * Operations
    , NamedOperation
    , readsOf
    , everyWriteOf
    , writesOf
    , newIdentifier
    , interleaved
    ) where

import Control.Concurrent (forkFinally, killThread, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, throwIO)
import Control.Monad (forM, void)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, addUTCTime)
import Data.Tree (Tree (..))
import Database.SQLite.Simple (Connection, Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article (Article (..), ArticleState (..), Change (..), mkTitle, noTags)
import Eselsohr.Capability
import Eselsohr.Id (ArticleId, CapabilityId, parseArticleId, parseCapabilityId)
import Eselsohr.Link (LinkName, LinkRequest (..), LinkScope (..), mkLinkName)
import Eselsohr.Listing (Filter (..), unlimited)
import Eselsohr.Store.SQLite.Articles
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerHash, newBearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Descendants (listLinks, revokeLink)
import Eselsohr.Store.SQLite.Grants (describeGrant)
import Eselsohr.Store.SQLite.Links (issueLink, linkLimits)
import Eselsohr.WebUrl (WebUrl, parseWebUrl)
import SqliteFixtures

------------------------------------------------------------------------
-- The tree
------------------------------------------------------------------------

grantTree :: Tree StoredGrant
grantTree =
    Node
        rootFixture{storedGrant = (storedGrant rootFixture){grantId = identifierOf 1}, storedTokenHash = bearerHash (bearerOf 1)}
        [ Node
            (grantBelow 1 2 everyPermission whole 90 (Just "Tablet"))
            [ Node (grantBelow 2 3 everyPermission article (-10) (Just "Tablet")) [Node (atDepth 3 (grantBelow 3 4 (Set.fromList [ReadArticles, Delegate, InspectLinks]) article (-20) Nothing)) []]
            , Node (grantBelow 2 5 everyPermission whole 60 Nothing) []
            ]
        , Node (grantBelow 1 6 (Set.fromList [AddArticles, Delegate, InspectLinks]) whole 80 Nothing) [Node (grantBelow 6 7 (Set.singleton AddArticles) (OneArticle collection otherIdentifier) 70 (Just "Contributor")) []]
        ]
  where
    whole = WholeCollection collection
    article = OneArticle collection articleIdentifier

-- | The numbers are those of the parent and of the new grant, whose depth is 1 if the owner is the parent, and otherwise 2.
grantBelow :: Int -> Int -> Permissions -> Scope -> Integer -> Maybe Text -> StoredGrant
grantBelow parent number permissions scope seconds =
    StoredGrant (GrantSnapshot (identifierOf number) (Just (identifierOf parent)) scope permissions (Just (later seconds)) (if parent == 1 then 1 else 2) Nothing Nothing) (bearerHash (bearerOf number))

atDepth :: Int -> StoredGrant -> StoredGrant
atDepth depth stored = stored{storedGrant = (storedGrant stored){grantDepth = depth}}

-- | The grants of 'grantTree', of which the one with this number has this state.
treeWith :: Maybe OneTime -> Int -> [StoredGrant]
treeWith state number = map (\stored -> if isNumber number stored then inState state stored else stored) (toList grantTree)

inState :: Maybe OneTime -> StoredGrant -> StoredGrant
inState state stored = stored{storedGrant = (storedGrant stored){grantOneTime = state}}

isNumber :: Int -> StoredGrant -> Bool
isNumber number stored = grantId (storedGrant stored) == identifierOf number

-- | Identifiers in another order than the numbers 1 to 9.
identifierOf :: Int -> CapabilityId
identifierOf number = valid (parseCapabilityId ("123e4567-e89b-42d3-a456-" <> Text.justifyRight 12 '0' (Text.show (number * 7 `mod` 10))))

bearerOf :: Int -> Bearer
bearerOf number = valid (newBearer collection (ByteString.replicate 32 (fromIntegral number)))

everyPermission :: Permissions
everyPermission = Set.fromList [minBound .. maxBound]

named :: Text -> LinkName
named = valid . mkLinkName

otherArticle :: StoredArticle
otherArticle = articleFixture{storedArticle = (storedArticle articleFixture){articleId = otherIdentifier, articleTitle = valid (mkTitle "Other article"), articleUrl = valid (parseWebUrl "https://example.com/other")}}

otherIdentifier :: ArticleId
otherIdentifier = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174010")

instant :: UTCTime
instant = fromTimestamp 1800000000000000

later :: Integer -> UTCTime
later seconds = addUTCTime (fromInteger seconds) instant

------------------------------------------------------------------------
-- Stored trees
------------------------------------------------------------------------

withTree :: (Connection -> IO a) -> IO a
withTree = withTreeFile . const

withTreeFile :: (FilePath -> Connection -> IO a) -> IO a
withTreeFile = withGrants (toList grantTree)

withGrants :: [StoredGrant] -> (FilePath -> Connection -> IO a) -> IO a
withGrants grants use = withEmptyDatabase $ \path _ connection -> do
    createSchema connection collection
    mapM_ (insertArticle connection) [articleFixture, otherArticle]
    insertGrants connection collection grants
    use path connection

-- | Every stored grant with its permissions, in the order of insertion.
storedGrants :: Connection -> IO [StoredGrant]
storedGrants connection = do
    rows <- SQL.query_ connection "SELECT id, token_hash, parent_id, scope_article_id, expires_at, depth, petname, one_time, additions_left FROM capability ORDER BY rowid"
    forM rows $ \row -> do
        permissions <- SQL.query connection "SELECT capability_id, permission FROM capability_permission WHERE capability_id = ?" (Only (rowGrantId row))
        requireRight (fromGrantRows collection row permissions)

------------------------------------------------------------------------
-- Operations
------------------------------------------------------------------------

type NamedOperation = (String, Connection -> IO UTCTime -> IO (Either StoreError ()))

-- | Every operation except the deletion of the collection and the opening of a one-time link, which all succeed for a usable link with every permission on the collection.
readsOf, everyWriteOf :: Int -> [NamedOperation]
readsOf number =
    [ ("description", \connection clock -> void <$> describeGrant connection (bearerOf number) clock)
    , ("article", \connection clock -> void <$> readArticle connection (bearerOf number) clock articleIdentifier)
    , ("list", \connection clock -> void <$> listArticles connection (bearerOf number) clock (unlimited Everything 1) Nothing)
    , ("preview", \connection clock -> void <$> previewAddition connection (bearerOf number) clock 5000 newUrl)
    , ("links", \connection clock -> void <$> listLinks connection (bearerOf number) clock)
    ]
everyWriteOf number =
    writesOf number
        <> [ ("addition", \connection clock -> void <$> addArticle connection (bearerOf number) clock 5000 (pure newIdentifier) newUrl (articleTitle (storedArticle articleFixture)))
           , ("read state", \connection clock -> void <$> editArticle connection (bearerOf number) clock otherIdentifier (NewReadState Read :| []) 0)
           , ("article deletion", \connection clock -> deleteArticle connection (bearerOf number) clock otherIdentifier)
           ]

newIdentifier :: ArticleId
newIdentifier = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174011")

newUrl :: WebUrl
newUrl = valid (parseWebUrl "https://example.com/new")

-- | An edit, an issuance, and the revocation of a missing link, for tests that need only some writes.
writesOf :: Int -> [NamedOperation]
writesOf number =
    [ ("edit", \connection clock -> void <$> editArticle connection (bearerOf number) clock articleIdentifier (NewTitle (articleTitle (storedArticle articleFixture)) :| [NewTags noTags]) 0)
    , ("issuance", \connection clock -> issueLink connection (bearerOf number) clock linkLimits fixedBytes readRequest{requestedScope = LinkToArticle articleIdentifier} >>= traverse (void . requireIssued . Right @StoreError))
    , ("revocation", \connection clock -> revokeLink connection (bearerOf number) clock (identifierOf 8))
    ]

-- | Hold the first operation at its clock, inside its transaction, until the second one waits for it.
interleaved :: (IO UTCTime -> IO a) -> IO b -> IO (a, b)
interleaved first second = do
    entered <- newEmptyMVar
    release <- newEmptyMVar
    finished <- newEmptyMVar
    bracket (forkFinally (first (instant <$ (putMVar entered () >> takeMVar release))) (putMVar finished)) killThread $ \_ -> do
        await (takeMVar entered)
        result <- blockedUntil (putMVar release ()) second
        (,result) <$> (await (takeMVar finished) >>= either throwIO pure)
