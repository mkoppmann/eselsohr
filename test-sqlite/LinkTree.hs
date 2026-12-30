{- |
Module      : LinkTree
Description : Stored collections with numbered links, and operations on them

Number 1 is the link of the owner, and 'identifierOf' and 'bearerOf' compute the identifier and the bearer of any other number up to 9.
'withOwner' and 'withBoth' store articles and only this link, 'linkWith' adds one more, and 'withTree' stores all links of 'grantTree', which has every kind of scope and permission, names, and expired links.
-}
module LinkTree
    ( -- * The tree
      grantTree
    , ownerLink
    , grantBelow
    , atDepth
    , treeWith
    , inState
    , isNumber
    , identifierOf
    , bearerOf
    , bearerIn
    , everyPermission
    , without
    , named
    , bothArticles
    , otherArticle
    , otherIdentifier
    , instant
    , later

      -- * Stored trees
    , withOwner
    , withBoth
    , linkWith
    , withTree
    , withGrants
    , storedGrants

      -- * Operations
    , holderOf
    , through
    , pausedBy
    , NamedOperation
    , everyRead
    , everyWrite
    , newIdentifier
    , newUrl
    , newBookmark
    ) where

import Control.Monad (void)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, addUTCTime)
import Data.Tree (Tree (..))
import Database (withTransaction)
import Eselsohr.Article (Article (..), ArticleState (..), Change (..), mkTitle, newArticle, noTags, parseTags, retag, setReadState)
import Eselsohr.BookmarkFile (Bookmark (..))
import Eselsohr.Capability
import Eselsohr.Id (ArticleId, CapabilityId, CollectionId, parseArticleId, parseCapabilityId)
import Eselsohr.Link (LinkName, LinkRequest (..), mkLinkName)
import Eselsohr.Listing (Filter (..), unlimited)
import Eselsohr.SQLite (Connection, Only (..))
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store.SQLite.Articles
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerHash, newBearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Descendants (listLinks, revokeLink)
import Eselsohr.Store.SQLite.Grants (describeGrant)
import Eselsohr.Store.SQLite.Holder (Holder (..), newHolder)
import Eselsohr.Store.SQLite.Import (importBookmarks)
import Eselsohr.Store.SQLite.Links (issueLink, linkLimits)
import Eselsohr.WebUrl (WebUrl, parseWebUrl)
import SqliteFixtures

------------------------------------------------------------------------
-- The tree
------------------------------------------------------------------------

grantTree :: Tree StoredGrant
grantTree =
    Node
        ownerLink
        [ Node
            (grantBelow 1 2 everyPermission whole 90 (Just "Tablet"))
            [ Node (grantBelow 2 3 everyPermission article (-10) (Just "Tablet")) [Node (atDepth 3 (grantBelow 3 4 (Set.fromList [ReadArticles, Delegate, InspectLinks]) article (-20) Nothing)) []]
            , Node (grantBelow 2 5 everyPermission whole 60 Nothing) []
            ]
        , Node (grantBelow 1 6 (Set.fromList [AddArticles, Delegate, InspectLinks]) whole 80 Nothing) [Node (grantBelow 6 7 (Set.singleton AddArticles) (OneArticle otherIdentifier) 70 (Just "Contributor")) []]
        ]
  where
    whole = WholeCollection
    article = OneArticle articleIdentifier

ownerLink :: StoredGrant
ownerLink = StoredGrant (GrantSnapshot (identifierOf 1) Nothing WholeCollection everyPermission Nothing 0 Nothing Nothing) (bearerHash (bearerOf 1)) Nothing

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

-- | Identifiers in another order than the numbers 1 to 9, so that a test notices if something is sorted by them.
identifierOf :: Int -> CapabilityId
identifierOf number = valid (parseCapabilityId ("123e4567-e89b-42d3-a456-" <> Text.justifyRight 12 '0' (Text.show (number * 7 `mod` 10))))

bearerOf :: Int -> Bearer
bearerOf = bearerIn collection

bearerIn :: CollectionId -> Int -> Bearer
bearerIn owner number = valid (newBearer owner (ByteString.replicate 32 (fromIntegral number)))

everyPermission :: Permissions
everyPermission = Set.fromList [minBound .. maxBound]

-- | Every other permission.
without :: Permission -> [Permission]
without permission = filter (/= permission) [minBound .. maxBound]

named :: Text -> LinkName
named = valid . mkLinkName

bothArticles :: [StoredArticle]
bothArticles = [articleFixture, otherArticle]

-- | An article that has only one tag in common with 'articleFixture'.
otherArticle :: StoredArticle
otherArticle = StoredArticle (setReadState Read (retag (valid (parseTags "haskell, security")) article)) 7
  where
    article = newArticle otherIdentifier (valid (mkTitle "Other article")) (valid (parseWebUrl "https://example.com/other")) (fromTimestamp 2345678)

otherIdentifier :: ArticleId
otherIdentifier = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174010")

instant :: UTCTime
instant = fromTimestamp 1800000000000000

later :: Integer -> UTCTime
later seconds = addUTCTime (fromInteger seconds) instant

------------------------------------------------------------------------
-- Stored trees
------------------------------------------------------------------------

-- | Supply a collection with these articles and the holder of its only link, the one of the owner.
withOwner :: [StoredArticle] -> (Connection -> Holder -> IO a) -> IO a
withOwner articles use = withStored articles [ownerLink] $ \connection -> use connection (holderOf connection 1)

withBoth :: (Connection -> Holder -> IO a) -> IO a
withBoth = withOwner bothArticles

-- | Store link 9 for 90 seconds below the one of the owner, in place of a previous one.
linkWith :: Connection -> [Permission] -> Scope -> IO Holder
linkWith connection permissions scope = do
    SQL.execute connection "DELETE FROM capability WHERE token_hash = ?" (Only (bearerHash (bearerOf 9)))
    insertGrant connection (grantBelow 1 9 (Set.fromList permissions) scope 90 Nothing)
    pure (holderOf connection 9)

-- | Supply a collection with 'articleFixture', 'otherArticle', and the links of 'grantTree'.
withTree :: (Connection -> IO a) -> IO a
withTree = withGrants (toList grantTree)

withGrants :: [StoredGrant] -> (Connection -> IO a) -> IO a
withGrants = withStored bothArticles

withStored :: [StoredArticle] -> [StoredGrant] -> (Connection -> IO a) -> IO a
withStored articles grants = withDatabaseOf $ \connection -> do
    withTransaction connection $ mapM_ (insertArticle connection) articles
    insertGrants connection grants

-- | Every stored grant with its permissions, in the order of insertion.
storedGrants :: Connection -> IO [StoredGrant]
storedGrants connection = SQL.query_ connection (selectGrants <> " ORDER BY rowid") >>= mapM (requireRight . fromGrantRow)

------------------------------------------------------------------------
-- Operations
------------------------------------------------------------------------

-- | The holder of a link, whose clock shows 'instant'.
holderOf :: Connection -> Int -> Holder
holderOf connection number = newHolder connection (bearerOf number) (pure instant)

-- | The same holder with the file opened a second time.
through :: Connection -> Holder -> Holder
through connection holder = newHolder connection (holderBearer holder) (holderClock holder)

-- | The holder whose clock also runs an action, which is then inside the transaction of an operation.
pausedBy :: Holder -> IO () -> Holder
pausedBy holder pause = holder{holderClock = holderClock holder <* pause}

type NamedOperation = (String, Holder -> IO (Either StoreError ()))

-- | Every operation except the deletion of the collection and the opening of a one-time link, which all succeed for a usable link with every permission on the collection.
everyRead, everyWrite :: [NamedOperation]
everyRead =
    [ ("description", fmap void . describeGrant)
    , ("article", \holder -> void <$> readArticle holder articleIdentifier)
    , ("list", \holder -> void <$> listArticles holder (unlimited Everything 1) Nothing)
    , ("export", fmap void . readAllArticles)
    , ("preview", \holder -> void <$> previewAddition holder 5000 newUrl)
    , ("links", fmap void . listLinks)
    ]
everyWrite =
    [ ("edit", \holder -> void <$> editArticle holder articleIdentifier (NewTitle (articleTitle (storedArticle articleFixture)) :| [NewTags noTags]) 0)
    , ("read state", \holder -> void <$> editArticle holder otherIdentifier (NewReadState Unread :| []) 7)
    , ("addition", \holder -> void <$> addArticle holder 5000 (pure newIdentifier) newUrl (articleTitle (storedArticle articleFixture)))
    , ("import", \holder -> void <$> importBookmarks holder 5000 (pure newIdentifier) [newBookmark])
    , ("issuance", \holder -> issueLink holder linkLimits fixedBytes readRequest{requestedScope = OneArticle articleIdentifier} >>= traverse (void . requireIssued . Right @StoreError))
    , ("revocation of a missing link", (`revokeLink` identifierOf 8))
    , ("article deletion", (`deleteArticle` articleIdentifier))
    ]

-- | An identifier and a URL that no stored article has.
newIdentifier :: ArticleId
newIdentifier = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174011")

newUrl :: WebUrl
newUrl = valid (parseWebUrl "https://example.com/new")

newBookmark :: Bookmark
newBookmark = Bookmark 1 newUrl (articleTitle (storedArticle articleFixture)) noTags Unread Nothing []
