{- |
Module      : LinkTree
Description : A stored tree of links and operations that compete for it

'grantTree' has every kind of scope and permission, names, and expired links, and 'withTree' and 'withTreeFile' store it with two articles.
Its grants have numbers from 1, the owner’s, to 7, from which 'identifierOf' and 'bearerOf' compute the identifiers and the bearers, also those of links that 'grantBelow' adds.
'withGrants' stores other grants with the same articles, and 'storedGrants' reads all grants back.

'writesOf' are operations that change the collection with one of these bearers, and 'interleaved' lets one operation wait for another one on a second connection.
-}
module LinkTree
    ( -- * The tree
      grantTree
    , grantBelow
    , atDepth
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

      -- * Competing operations
    , writesOf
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
import Eselsohr.Article (Article (..), Change (..), mkTitle, noTags)
import Eselsohr.Capability
import Eselsohr.Id (ArticleId, CapabilityId, parseArticleId, parseCapabilityId)
import Eselsohr.Link (LinkName, LinkRequest (..), LinkScope (..), mkLinkName)
import Eselsohr.Store.SQLite.Articles (StoreError (..), editArticle)
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerHash, newBearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Descendants (revokeLink)
import Eselsohr.Store.SQLite.Links (issueLink, linkLimits)
import Eselsohr.Store.SQLite.Schema (initializeSchema)
import Eselsohr.WebUrl (parseWebUrl)
import SqliteFixtures

------------------------------------------------------------------------
-- The tree
------------------------------------------------------------------------

-- | The stored grants, whose numbers follow the order of their insertion.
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

-- | A grant below another one, at depth one if this is the owner and otherwise at depth two.
grantBelow :: Int -> Int -> Permissions -> Scope -> Integer -> Maybe Text -> StoredGrant
grantBelow parent number permissions scope seconds =
    StoredGrant (GrantSnapshot (identifierOf number) (Just (identifierOf parent)) scope permissions (Just (later seconds)) (if parent == 1 then 1 else 2)) (bearerHash (bearerOf number))

atDepth :: Int -> StoredGrant -> StoredGrant
atDepth depth stored = stored{storedGrant = (storedGrant stored){grantDepth = depth}}

-- | The identifiers of the numbers 1 to 9, in an order that differs from the one of the numbers.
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
    requireRight =<< initializeSchema connection collection
    mapM_ (insertArticle connection) [articleFixture, otherArticle]
    insertGrants connection collection grants
    use path connection

-- | Every stored grant with its permissions, in the order of insertion.
storedGrants :: Connection -> IO [StoredGrant]
storedGrants connection = do
    rows <- SQL.query_ connection "SELECT id, token_hash, parent_id, scope_article_id, expires_at, depth, petname FROM capability ORDER BY rowid"
    forM rows $ \row -> do
        permissions <- SQL.query connection "SELECT capability_id, permission FROM capability_permission WHERE capability_id = ?" (Only (rowGrantId row))
        requireRight (fromGrantRows collection row permissions)

------------------------------------------------------------------------
-- Competing operations
------------------------------------------------------------------------

-- | An edit, an issuance, and the revocation of a missing link, which all succeed for a valid link with every permission.
writesOf :: Int -> [(String, Connection -> IO UTCTime -> IO (Either StoreError ()))]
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
