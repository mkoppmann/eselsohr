{- |
Module      : OwnedCollection
Description : A collection with fixed bearers for its owner and others

'withOwner' stores only the grant of the owner, whose bearer is 'goldenToken'. 'otherToken' belongs to 'otherCollection'.
The hashes were computed without the tested code, over the specified prefix, the UUID bytes, and the secret.
-}
module OwnedCollection
    ( -- * Bearers and their hashes
      goldenToken
    , goldenDigest
    , otherToken
    , otherDigest
    , zeroToken
    , zeroDigest
    , ffToken
    , ffDigest
    , bearerFor
    , ownerFixture

      -- * Times
    , instant
    , deadline

      -- * Collections
    , withOwner
    , secondArticle
    , loosenArticles
    ) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article (Article (..), parseTags)
import Eselsohr.Capability (GrantSnapshot (..), Scope (..))
import Eselsohr.Id (CollectionId, parseArticleId)
import Eselsohr.Store.SQLite.Bearer (Bearer, parseBearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.WebUrl (parseWebUrl)
import SqliteFixtures

------------------------------------------------------------------------
-- Bearers and their hashes
------------------------------------------------------------------------

goldenToken, otherToken, zeroToken, ffToken :: Text
goldenToken = "v2.Ej5FZ-ibQtOkVkJmFBdAAA.AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8"
otherToken = "v2.Ej5FZ-ibQtOkVkJmFBdAAQ.AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8"
zeroToken = "v2.Ej5FZ-ibQtOkVkJmFBdAAA.AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
ffToken = "v2.Ej5FZ-ibQtOkVkJmFBdAAA.__________________________________________8"

goldenDigest, otherDigest, zeroDigest, ffDigest :: ByteString
goldenDigest = ByteString.pack [107, 18, 10, 209, 193, 206, 169, 58, 156, 28, 56, 130, 52, 91, 113, 24, 71, 105, 1, 75, 47, 246, 12, 29, 171, 181, 115, 70, 240, 171, 136, 81]
otherDigest = ByteString.pack [68, 17, 238, 58, 238, 223, 67, 57, 53, 76, 93, 21, 167, 221, 77, 146, 248, 60, 220, 130, 19, 170, 32, 30, 50, 4, 145, 0, 102, 197, 181, 188]
zeroDigest = ByteString.pack [221, 171, 236, 24, 2, 110, 188, 13, 113, 55, 73, 62, 88, 216, 148, 63, 237, 66, 5, 33, 25, 216, 86, 240, 157, 237, 79, 97, 141, 151, 237, 91]
ffDigest = ByteString.pack [152, 126, 107, 251, 119, 15, 135, 73, 219, 201, 150, 210, 135, 177, 27, 63, 34, 33, 14, 98, 162, 155, 214, 211, 252, 70, 28, 174, 244, 49, 34, 200]

bearerFor :: Text -> IO Bearer
bearerFor = requireRight . parseBearer

ownerFixture :: CollectionId -> ByteString -> StoredGrant
ownerFixture owner digest = rootFixture{storedGrant = (storedGrant rootFixture){grantScope = WholeCollection owner}, storedTokenHash = digest}

------------------------------------------------------------------------
-- Times
------------------------------------------------------------------------

instant, deadline :: UTCTime
instant = fromTimestamp 1000000
deadline = fromTimestamp 2000000

------------------------------------------------------------------------
-- Collections
------------------------------------------------------------------------

-- | Supply a collection with these articles and the bearer of its owner.
withOwner :: [StoredArticle] -> (FilePath -> Connection -> Bearer -> IO a) -> IO a
withOwner articles use = withEmptyDatabase $ \path _ connection -> do
    createSchema connection collection
    insertGrant connection collection (ownerFixture collection goldenDigest)
    mapM_ (insertArticle connection) articles
    bearerFor goldenToken >>= use path connection

-- | An article that shares one tag with 'articleFixture', but not its URL, because a collection stores each URL once.
secondArticle :: StoredArticle
secondArticle = articleFixture{storedArticle = (storedArticle articleFixture){articleId = identifier, articleUrl = url, articleTags = tags}, storedRevision = 7}
  where
    identifier = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174008")
    url = valid (parseWebUrl "https://example.com/second")
    tags = valid (parseTags "haskell, security")

-- | Replace the table of articles by one without constraints and indexes.
loosenArticles :: Connection -> IO ()
loosenArticles connection =
    mapM_
        (SQL.execute_ connection)
        [ "PRAGMA foreign_keys = OFF"
        , "CREATE TABLE copy AS SELECT * FROM article"
        , "DROP TABLE article"
        , "CREATE TABLE article AS SELECT * FROM copy"
        , "PRAGMA foreign_keys = ON"
        ]
