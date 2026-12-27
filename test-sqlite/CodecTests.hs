{- |
Module      : CodecTests
Description : Stored value and SQL row conversion tests
-}
module CodecTests (codecTests) where

import Control.Exception (AsyncException (..), throwIO, try)
import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Data.Int (Int64)
import Data.List (subsequences)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, picosecondsToDiffTime)
import Eselsohr.Article
import Eselsohr.Capability (GrantSnapshot (..), OneTime (..), Permission (..))
import Eselsohr.SQLite (Connection, Only (..))
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store.SQLite.Codec
import SqliteFixtures
import Test.Tasty (TestTree, localOption, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (QuickCheckTests (..), testProperty)

codecTests :: TestTree
codecTests = testGroup "Storage codecs" [articleTests, timeTests, grantTests, sqlTests]

------------------------------------------------------------------------
-- Articles
------------------------------------------------------------------------

articleTests :: TestTree
articleTests =
    testGroup
        "Articles"
        [ testCase "UUID network order and article values stored in SQLite" $ do
            row <- requireRight (toArticleRow articleFixture)

            rowArticleId row @?= ByteString.init collectionBytes <> ByteString.singleton 2
            rowTitle row @?= "A title"
            rowUrl row @?= "https://example.com/"
            rowTags row @?= "functional programming, haskell"
            rowState row @?= "unread"
            rowCreatedAt row @?= 1234567
            rowRevision row @?= 0

            toCollectionBytes collection @?= collectionBytes
            fromCollectionBytes collectionBytes @?= Right collection
            assertSame (Right articleFixture) (fromArticleRow row)
        , testCase "read state is explicit" $ do
            let article = articleFixture{storedArticle = (storedArticle articleFixture){articleState = Read}}
            row <- requireRight (toArticleRow article)
            rowState row @?= "read"
            assertSame (Right article) (fromArticleRow row)
        , testCase "revision limits are checked before narrowing" $ do
            forM_ [-1, toInteger (maxBound :: Int64) + 1] $ \revision ->
                assertLeft UnrepresentableValue (toArticleRow articleFixture{storedRevision = revision})

            let article = articleFixture{storedRevision = toInteger (maxBound :: Int64)}
            row <- requireRight (toArticleRow article)
            rowRevision row @?= maxBound
            assertSame (Right article) (fromArticleRow row)

            assertLeft InvalidValue (fromArticleRow row{rowRevision = -1})
        , testCase "invalid IDs and noncanonical or invalid text are rejected" $ do
            row <- requireRight (toArticleRow articleFixture)
            forM_ malformedUuids $ \identifier -> do
                assertLeft InvalidValue (fromArticleRow row{rowArticleId = identifier})
                assertLeft InvalidValue (fromCollectionBytes identifier)
            forM_ ["", " A title", "A title ", Text.replicate 501 "a"] $ \title ->
                assertLeft InvalidValue (fromArticleRow row{rowTitle = title})
            forM_ ["", "javascript:alert(1)", "HTTPS://EXAMPLE.COM/"] $ \url ->
                assertLeft InvalidValue (fromArticleRow row{rowUrl = url})
            forM_ ["Haskell", " haskell", "haskell,", "haskell,functional programming", "haskell, functional programming", "haskell, haskell", Text.replicate 51 "a", Text.intercalate ", " (map (Text.singleton . toEnum) [97 .. 107])] $ \tags ->
                assertLeft InvalidValue (fromArticleRow row{rowTags = tags})
            assertLeft InvalidValue (fromArticleRow row{rowState = "Read"})
        ]

------------------------------------------------------------------------
-- Exact Unix microseconds
------------------------------------------------------------------------

timeTests :: TestTree
timeTests =
    testGroup
        "Exact Unix microseconds"
        [ testCase "epoch, negative time, and day boundaries" $ do
            fromTimestamp 0 @?= UTCTime (fromGregorian 1970 1 1) 0
            fromTimestamp 1 @?= UTCTime (fromGregorian 1970 1 1) (picosecondsToDiffTime 1000000)
            fromTimestamp (-1) @?= UTCTime (fromGregorian 1969 12 31) (picosecondsToDiffTime 86399999999000000)
            fromTimestamp 86400000000 @?= UTCTime (fromGregorian 1970 1 2) 0
            fromTimestamp (-86400000000) @?= UTCTime (fromGregorian 1969 12 31) 0
            forM_ [minBound, maxBound] $ \micros -> toTimestamp (fromTimestamp micros) @?= Right micros
        , testCase "submicroseconds, leap seconds, and overflow are rejected" $ do
            forM_ [-1, 1, 999999, 86400 * 10 ^ (12 :: Int)] $ \picos ->
                toTimestamp (UTCTime (fromGregorian 1970 1 1) (picosecondsToDiffTime picos)) @?= Left UnrepresentableValue
            toTimestamp (addUTCTime 0.000001 (fromTimestamp maxBound)) @?= Left UnrepresentableValue
            toTimestamp (addUTCTime (-0.000001) (fromTimestamp minBound)) @?= Left UnrepresentableValue
            let article = (storedArticle articleFixture){articleCreatedAt = UTCTime (fromGregorian 1970 1 1) (picosecondsToDiffTime 1)}
            assertLeft UnrepresentableValue (toArticleRow articleFixture{storedArticle = article})
        , localOption (QuickCheckTests 500) . testProperty "every sampled Int64 survives an exact round trip" $ \micros ->
            toTimestamp (fromTimestamp micros) == Right micros
        , localOption (QuickCheckTests 500) . testProperty "article rows round trip timestamps and nonnegative revisions" $ \micros revision readState ->
            let article =
                    articleFixture
                        { storedArticle = (storedArticle articleFixture){articleCreatedAt = fromTimestamp micros, articleState = if readState then Read else Unread}
                        , storedRevision = abs (toInteger (revision :: Int64)) `min` toInteger (maxBound :: Int64)
                        }
             in (toArticleRow article >>= fromArticleRow) == Right article
        ]

------------------------------------------------------------------------
-- Grant assembly
------------------------------------------------------------------------

grantTests :: TestTree
grantTests =
    testGroup
        "Grant assembly"
        [ testCase "root permissions use the specified SQLite strings and enum order" $ do
            row <- requireRight (toGrantRow rootFixture)

            rowGrantId row @?= ByteString.init collectionBytes <> ByteString.singleton 3
            rowParentId row @?= Nothing
            rowScopeArticleId row @?= Nothing
            rowExpiresAt row @?= Nothing
            rowDepth row @?= 0
            rowPermissions row @?= ["read", "add", "title", "tags", "state", "delete", "delegate", "inspect", "revoke"]

            assertSame (Right rootFixture) (fromGrantRow row)
            assertSame (Right rootFixture) (fromGrantRow row{rowPermissions = reverse (rowPermissions row)})
            assertLeft InvalidValue (fromGrantRow row{rowPermissions = drop 1 (rowPermissions row)})
        , testCase "expired grants and optional petnames round trip unchanged" $ do
            forM_ [Nothing, Just "", Just "  phone\NUL\n"] $ \petname -> do
                let grant = childFixture{storedPetname = petname}
                row <- requireRight (toGrantRow grant)
                rowExpiresAt row @?= Just (-1)
                rowPetname row @?= petname
                assertSame (Right grant) (fromGrantRow row)
        , testCase "every set of permissions round trips, also the empty one" $
            forM_ (subsequences [minBound .. maxBound]) $ \permissions -> do
                let grant = childFixture{storedGrant = (storedGrant childFixture){grantPermissions = Set.fromList permissions}}
                row <- requireRight (toGrantRow grant)
                assertSame (Right grant) (fromGrantRow row{rowPermissions = reverse (rowPermissions row)})
        , testCase "the state of a one-time grant round trips, and an unknown one is rejected" $ do
            forM_ [(Nothing, Nothing), (Just Unopened, Just "unopened"), (Just Opened, Just "opened")] $ \(state, stored) -> do
                let grant = childFixture{storedGrant = (storedGrant childFixture){grantOneTime = state}}
                row <- requireRight (toGrantRow grant)
                rowOneTime row @?= stored
                assertSame (Right grant) (fromGrantRow row)
            row <- requireRight (toGrantRow childFixture)
            forM_ ["", "Opened", "unopened "] $ \unknown ->
                assertLeft InvalidValue (fromGrantRow row{rowOneTime = Just unknown})
        , testCase "the additions left round trip, and other numbers or one without AddArticles are rejected" $ do
            let limited = childFixture{storedGrant = (storedGrant childFixture){grantPermissions = Set.singleton AddArticles, grantAdditionsLeft = Just 1000}}
            forM_ [Nothing, Just 0, Just 1, Just 1000] $ \additions -> do
                let grant = limited{storedGrant = (storedGrant limited){grantAdditionsLeft = additions}}
                row <- requireRight (toGrantRow grant)
                rowAdditionsLeft row @?= fromIntegral <$> additions
                assertSame (Right grant) (fromGrantRow row)
            row <- requireRight (toGrantRow limited)
            forM_ [minBound, -1, 1001, maxBound] $ \number ->
                assertLeft InvalidValue (fromGrantRow row{rowAdditionsLeft = Just number})
            assertLeft InvalidValue (fromGrantRow row{rowPermissions = []})
        , testCase "duplicate and unknown permissions are rejected" $ do
            row <- requireRight (toGrantRow childFixture)
            forM_ [["read", "read"], ["owner"], ["Read"], [""]] $ \permissions ->
                assertLeft InvalidValue (fromGrantRow row{rowPermissions = permissions})
        , testCase "grant row IDs, hash lengths, parent IDs, deadlines, and depths are checked" $ do
            row <- requireRight (toGrantRow childFixture)
            forM_ malformedUuids $ \identifier -> do
                assertLeft InvalidValue (fromGrantRow row{rowGrantId = identifier})
                assertLeft InvalidValue (fromGrantRow row{rowParentId = Just identifier})
                assertLeft InvalidValue (fromGrantRow row{rowScopeArticleId = Just identifier})
            forM_ [0, 31, 33] $ \size ->
                assertLeft InvalidValue (fromGrantRow row{rowTokenHash = ByteString.replicate size 0})
            forM_ [minBound, -1, 0, 5, maxBound] $ \depth ->
                assertLeft InvalidValue (fromGrantRow row{rowDepth = depth})
            assertLeft InvalidValue (fromGrantRow row{rowParentId = Just (rowGrantId row)})
            assertLeft InvalidValue (fromGrantRow row{rowExpiresAt = Nothing})
        , testCase "malformed roots are rejected" $ do
            row <- requireRight (toGrantRow rootFixture)
            assertLeft InvalidValue (fromGrantRow row{rowDepth = 1})
            assertLeft InvalidValue (fromGrantRow row{rowExpiresAt = Just 0})
            assertLeft InvalidValue (fromGrantRow row{rowScopeArticleId = Just collectionBytes})
            forM_ ["unopened", "opened"] $ \state ->
                assertLeft InvalidValue (fromGrantRow row{rowOneTime = Just state})
            assertLeft InvalidValue (fromGrantRow row{rowAdditionsLeft = Just 1})
        , testCase "encoding rejects invalid grant fields or hash length, and times SQLite cannot store" $ do
            assertLeft InvalidValue (toGrantRow childFixture{storedTokenHash = ByteString.empty})
            forM_ [Nothing, Just (fromTimestamp 0)] $ \expiry ->
                assertLeft InvalidValue (toGrantRow rootFixture{storedGrant = (storedGrant rootFixture){grantExpiresAt = expiry, grantDepth = 1}})
            assertLeft InvalidValue (toGrantRow childFixture{storedGrant = (storedGrant childFixture){grantParentId = Just childIdentifier}})
            assertLeft InvalidValue (toGrantRow childFixture{storedGrant = (storedGrant childFixture){grantAdditionsLeft = Just 1}})
            let precise = UTCTime (fromGregorian 1970 1 1) (picosecondsToDiffTime 1)
            assertLeft UnrepresentableValue (toGrantRow childFixture{storedGrant = (storedGrant childFixture){grantExpiresAt = Just precise}})
        ]

------------------------------------------------------------------------
-- SQL instances
------------------------------------------------------------------------

sqlTests :: TestTree
sqlTests =
    testGroup
        "SQL instances"
        [ testCase "article and grant DTOs round trip through SQLite" . withDatabase $ \connection -> do
            insertArticle connection articleFixture
            insertGrant connection rootFixture
            insertGrant connection childFixture

            rows <- requireRight =<< catchConversionErrors (SQL.query_ connection selectArticles :: IO [ArticleRow])
            assertSame (Right [articleFixture]) (traverse fromArticleRow rows)

            forM_ [rootFixture, childFixture] $ \grant -> do
                found <- requireRight =<< catchConversionErrors (SQL.query connection (selectGrants <> " WHERE id = ?") (Only (toCapabilityBytes (grantId (storedGrant grant)))))
                assertSame (Right [grant]) (traverse fromGrantRow found)
        , testCase "wrong article column types, nulls, and column counts return InvalidValue" . withDatabase $ \connection -> do
            row <- requireRight (toArticleRow articleFixture)
            let fields = selected row
            forM_ (zip [0 ..] fields) $ \(index, field) -> do
                let wrong = case field of
                        SQL.Text _ -> SQL.Integer 1
                        _ -> SQL.Text "private stored value"
                forM_ [wrong, SQL.Null] $ \replacement ->
                    queryArticle connection (take index fields <> [replacement] <> drop (index + 1) fields) >>= assertLeft InvalidValue
            catchConversionErrors (SQL.query_ connection "SELECT 'private stored value'" :: IO [ArticleRow]) >>= assertLeft InvalidValue
            catchConversionErrors (SQL.query connection "SELECT ?, ?, ?, ?, ?, ?, ?, ?" (fields <> [SQL.Text "extra"]) :: IO [ArticleRow]) >>= assertLeft InvalidValue
        , testCase "invalid values remain a distinct checked decoding step" . withDatabase $ \connection -> do
            row <- requireRight (toArticleRow articleFixture)
            [invalid] <- requireRight =<< queryArticle connection (selected row{rowState = "secret invalid state"})
            assertLeft InvalidValue (fromArticleRow invalid)
        , testCase "invalid UTF-8 is rejected at the query boundary" . withDatabase $ \connection ->
            catchConversionErrors (SQL.query_ connection "SELECT CAST(x'ff' AS TEXT)" :: IO [Only Text.Text]) >>= assertLeft InvalidValue
        , testCase "wrong grant column types return InvalidValue" . withDatabase $ \connection -> do
            row <- requireRight (toGrantRow childFixture)
            let fields = SQL.toRow row <> [SQL.Text "read"]
            forM_ [0 .. 9] $ \index ->
                catchConversionErrors (SQL.query connection "SELECT ?, ?, ?, ?, ?, ?, ?, ?, ?, ?" (take index fields <> [SQL.Real 1.5] <> drop (index + 1) fields) :: IO [GrantRow]) >>= assertLeft InvalidValue
        , testCase "unexpected, SQL, and cancellation exceptions propagate" . withDatabase $ \connection -> do
            try @CallbackFailure (catchConversionErrors (throwIO CallbackFailure :: IO ())) >>= (@?= Left CallbackFailure)
            try @AsyncException (catchConversionErrors (throwIO ThreadKilled :: IO ())) >>= (@?= Left ThreadKilled)
            result <- try @SQL.DatabaseError . catchConversionErrors $ (SQL.query_ connection "SELECT * FROM missing" :: IO [ArticleRow])
            case result of
                Left _ -> pure ()
                Right _ -> assertFailure "SQL exception was swallowed"
        ]

selected :: ArticleRow -> [SQL.Value]
selected row = [SQL.toValue (rowArticleId row), SQL.toValue (rowTitle row), SQL.toValue (rowUrl row), SQL.toValue (rowTags row), SQL.toValue (rowState row), SQL.toValue (rowCreatedAt row), SQL.toValue (rowRevision row)]

queryArticle :: Connection -> [SQL.Value] -> IO (Either CodecError [ArticleRow])
queryArticle connection fields = catchConversionErrors (SQL.query connection "SELECT ?, ?, ?, ?, ?, ?, ?" fields)

malformedUuids :: [ByteString.ByteString]
malformedUuids =
    [ ByteString.empty
    , ByteString.take 15 collectionBytes
    , collectionBytes <> ByteString.singleton 0
    , ByteString.replicate 16 0
    , ByteString.take 6 collectionBytes <> ByteString.singleton 0x12 <> ByteString.drop 7 collectionBytes
    , ByteString.take 8 collectionBytes <> ByteString.singleton 0x04 <> ByteString.drop 9 collectionBytes
    ]
