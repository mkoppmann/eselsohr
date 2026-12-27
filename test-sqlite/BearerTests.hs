{- |
Module      : BearerTests
Description : Tests of parsing bearers and finding their grants
-}
module BearerTests (bearerTests) where

import Control.Exception (evaluate)
import Control.Monad (forM_, (>=>))
import Data.Bits ((.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Base64.URL qualified as Base64
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Database.SQLite.Simple (Connection, Only (..))
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Capability (GrantSnapshot (..), Permission (..), Scope (..))
import Eselsohr.Id (CollectionId, parseCapabilityId)
import Eselsohr.Link (OpeningValue (..))
import Eselsohr.Store (GrantSummary (..))
import Eselsohr.Store.SQLite.Articles (StoreError (..))
import Eselsohr.Store.SQLite.Bearer
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Grants (describeGrant)
import Eselsohr.Store.SQLite.Holder (newHolder)
import GHC.Stack (HasCallStack)
import SqliteFixtures
import Test.Tasty (TestTree, localOption, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, QuickCheckTests (..), arbitrary, forAll, testProperty, vectorOf)

bearerTests :: TestTree
bearerTests = testGroup "Bearers" [parserTests, lookupTests]

------------------------------------------------------------------------
-- Canonical format
------------------------------------------------------------------------

parserTests :: TestTree
parserTests =
    testGroup
        "Canonical format"
        [ testCase "golden token exposes its collection and renders unchanged" $ do
            bearer <- bearerFor goldenToken
            bearerCollection bearer @?= collection
            renderBearer bearer @?= goldenToken
            Text.length goldenToken @?= 69
        , testCase "zero bytes and every byte value are representable secrets" $
            forM_ [0 .. 255] $ \byte -> do
                let token = encodeToken collectionBytes (ByteString.replicate 32 byte)
                bearer <- requireJust (parseBearer token)
                renderBearer bearer @?= token
        , testCase "malformed structure, versions, lengths, and alphabets are rejected" $ do
            let collectionText = "Ej5FZ-ibQtOkVkJmFBdAAA"
                secretText = "AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8"

            forM_
                ( [ ""
                  , Text.dropEnd 1 goldenToken
                  , goldenToken <> "A"
                  , "v1." <> Text.drop 3 goldenToken
                  , "V2." <> Text.drop 3 goldenToken
                  , "v3." <> Text.drop 3 goldenToken
                  , "v2.." <> secretText
                  , "v2." <> secretText <> "." <> collectionText
                  , "v2." <> Text.dropEnd 1 collectionText <> ".A" <> secretText
                  , "v2." <> collectionText <> "==." <> secretText <> "="
                  , "v2.123e4567-e89b-42d3-a456-426614174000." <> secretText
                  , "v2.%45" <> Text.drop 4 goldenToken
                  ]
                    <> [replaceCharacter 3 char goldenToken | char <- ['+', '/', '=', '.', ' ', '\t', '\n', '\0', 'é', '\xD800']]
                )
                $ assertNothing . parseBearer
        , testCase "unused bits must be zero in both fields" $ do
            forM_ ['B' .. 'P'] $ \char -> assertNothing (parseBearer (replaceCharacter 24 char goldenToken))
            forM_ ['9', '-', '_'] $ \char -> assertNothing (parseBearer (replaceCharacter 68 char goldenToken))
        , testCase "decoded UUID version and variant use domain validation" $ do
            forM_ [ByteString.replicate 16 0, replaceByte 6 0x12 collectionBytes, replaceByte 8 0xc4 collectionBytes] $ \identifier ->
                assertNothing (parseBearer (encodeToken identifier (ByteString.replicate 32 1)))
        , testCase "oversized input is rejected before decoding" $
            await (evaluate (parseBearer (Text.replicate 1000000 "A"))) >>= assertNothing
        , testCase "a bearer built from its parts renders the golden token and hash" $ do
            bearer <- requireJust (newBearer collection (ByteString.pack [0 .. 31]))
            renderBearer bearer @?= goldenToken
            bearerHash bearer @?= goldenDigest
            bearerCollection bearer @?= collection
        , testCase "a built bearer needs a 32-byte secret" $
            forM_ [0, 1, 31, 33, 64] $ \size ->
                assertNothing (newBearer collection (ByteString.replicate size 7))
        , testCase "a bearer and a value always lead to the same opened bearer, which another implementation of HMAC confirms" $
            forM_ [(goldenToken, "JVvxiBpgUFaI0tt6VEHvLiNSl-PpjcXsc8Wt3lCCOPA"), (otherToken, "nA_muSq5gMswoNXOnW1nsz3eUNFeF-lIbwJEQD5QfYk")] $ \(token, secret) -> do
                bearer <- bearerFor token
                opened <- requireJust (openedBearer bearer (OpeningValue (ByteString.pack [0x20 .. 0x3f])))
                (renderBearer opened, bearerCollection opened) @?= (Text.dropWhileEnd (/= '.') token <> secret, bearerCollection bearer)
        , testCase "another value or bearer leads to another opened bearer" $ do
            bearers <- mapM bearerFor [goldenToken, zeroToken, ffToken, otherToken]
            let values = [OpeningValue (ByteString.replicate 32 byte) | byte <- [0, 1, 0xff]]
            opened <- requireJust (sequence [openedBearer bearer value | bearer <- bearers, value <- values])
            Set.size (Set.fromList (map (Text.takeWhileEnd (/= '.') . renderBearer) opened)) @?= 12
        , testCase "an opened bearer needs a value of 32 bytes" $
            forM_ [0, 1, 31, 33, 64] $ \size -> do
                bearer <- bearerFor goldenToken
                assertNothing (openedBearer bearer (OpeningValue (ByteString.replicate size 7)))
        , localOption (QuickCheckTests 500) . testProperty "built bearers parse to the same token and hash" . forAll genParts $ \(identifier, secret) ->
            case fromCollectionBytes identifier of
                Left _ -> False
                Right owner -> case newBearer owner secret >>= \built -> (built,) <$> parseBearer (renderBearer built) of
                    Just (built, parsed) ->
                        renderBearer built == encodeToken identifier secret
                            && bearerHash parsed == bearerHash built
                            && bearerCollection parsed == owner
                    Nothing -> False
        , localOption (QuickCheckTests 500) . testProperty "generated UUIDv4 and secret bytes round trip" . forAll genParts $ \(identifier, secret) ->
            let token = encodeToken identifier secret
             in case (fromCollectionBytes identifier, parseBearer token) of
                    (Right expected, Just bearer) -> bearerCollection bearer == expected && renderBearer bearer == token
                    _ -> False
        ]

-- | A bearer can’t be shown.
assertNothing :: (HasCallStack) => Maybe Bearer -> Assertion
assertNothing = maybe (pure ()) (const (assertFailure "unexpected success"))

------------------------------------------------------------------------
-- Grant lookup
------------------------------------------------------------------------

lookupTests :: TestTree
lookupTests =
    testGroup
        "Grant lookup"
        [ testCase "a bearer finds the grant with the hash of its secret" $
            forM_ [(goldenToken, goldenDigest), (zeroToken, zeroDigest), (ffToken, ffDigest)] $ \(token, digest) -> withBearerDatabase collection digest $ \connection -> do
                present connection token >>= (@?= Right ownerSummary)
                forM_ (filter (/= token) [goldenToken, zeroToken, ffToken]) $ present connection >=> (@?= Left StoreDenied)
        , testCase "two grants of one collection are told apart" . withBearerDatabase collection goldenDigest $ \connection -> do
            insertArticle connection articleFixture
            insertGrant connection childFixture{storedGrant = (storedGrant childFixture){grantExpiresAt = Just expiry}, storedTokenHash = zeroDigest}
            present connection goldenToken >>= (@?= Right ownerSummary)
            present connection zeroToken >>= (@?= Right (GrantSummary (Set.singleton ReadArticles) (OneArticle articleIdentifier) (Just expiry) Set.empty Nothing))
        , testCase "an unknown bearer is denied, even if the permissions of the other grants are malformed" . withLooseDatabase $ \connection -> do
            SQL.execute_ connection "UPDATE capability_permission SET permission = 'unknown'"
            present connection zeroToken >>= (@?= Left StoreDenied)
            present connection goldenToken >>= (@?= Left StoreCorrupt)
        , testCase "a bearer is only valid for the collection in it" $
            withBearerDatabase collection goldenDigest $ \first -> withBearerDatabase otherCollection otherDigest $ \second -> do
                present first goldenToken >>= (@?= Right ownerSummary)
                present second otherToken >>= (@?= Right ownerSummary)
                present first otherToken >>= (@?= Left StoreCorrupt)
                present second goldenToken >>= (@?= Left StoreCorrupt)
        , testCase "a hash that was copied into another collection is worth nothing there" . withBearerDatabase otherCollection goldenDigest $ \connection -> do
            present connection goldenToken >>= (@?= Left StoreCorrupt)
            present connection otherToken >>= (@?= Left StoreDenied)
        , testCase "two grants with the same hash are corruption" . withLooseDatabase $ \connection -> do
            SQL.execute_ connection "INSERT INTO capability SELECT * FROM capability"
            present connection goldenToken >>= (@?= Left StoreCorrupt)
        , testCase "malformed fields of the grant are corruption" $
            corrupting
                [ "UPDATE capability SET id = NULL"
                , "UPDATE capability SET id = x'00'"
                , "UPDATE capability SET depth = 'private stored value'"
                , "UPDATE capability SET depth = 9223372036854775807"
                , "UPDATE capability SET expires_at = 0"
                , "UPDATE capability SET parent_id = id"
                , "UPDATE capability SET additions_left = 1"
                , "UPDATE capability SET additions_left = 'private stored value'"
                , "UPDATE capability SET petname = CAST(x'ff' AS TEXT)"
                ]
        , testCase "unknown, duplicate, missing, and malformed permissions are corruption" $
            corrupting
                [ "UPDATE capability_permission SET permission = 'unknown' WHERE permission = 'read'"
                , "UPDATE capability_permission SET permission = 'read' WHERE permission = 'add'"
                , "DELETE FROM capability_permission WHERE permission = 'read'"
                , "UPDATE capability_permission SET permission = NULL WHERE permission = 'read'"
                , "UPDATE capability_permission SET capability_id = x'00' WHERE permission = 'read'"
                , "INSERT INTO capability_permission SELECT * FROM capability_permission"
                , "INSERT INTO capability_permission SELECT id, NULL FROM capability"
                , "UPDATE capability_permission SET permission = CAST(permission AS BLOB) WHERE permission = 'read'"
                , "UPDATE capability_permission SET permission = iif(permission = 'read', 'read add', NULL) WHERE permission IN ('read', 'add')"
                ]
        , testCase "no more than ten permissions of a grant are read" . withLooseDatabase $ \connection -> do
            SQL.execute_ connection "DROP TABLE capability_permission"
            -- The eleventh row fails with an overflow.
            SQL.execute_ connection "CREATE VIEW capability_permission AS SELECT id AS capability_id, iif(value > 10, abs(-9223372036854775807 - 1), 'read') AS permission FROM capability, (WITH RECURSIVE numbers (value) AS (SELECT 1 UNION ALL SELECT value + 1 FROM numbers LIMIT 11) SELECT value FROM numbers)"
            present connection goldenToken >>= (@?= Left StoreCorrupt)
        , testCase "a damaged index gives a link no permission of another one" . withEmptyDatabase $ \path _ connection -> do
            createSchema connection collection
            insertArticle connection articleFixture
            let below digest grant = childFixture{storedGrant = grant{grantExpiresAt = Just expiry}, storedTokenHash = digest}
                next = (storedGrant childFixture){grantId = nextIdentifier, grantPermissions = Set.singleton DeleteArticles}
            mapM_ (insertGrant connection) [rootFixture{storedTokenHash = goldenDigest}, below zeroDigest (storedGrant childFixture), below ffDigest next]
            present connection zeroToken >>= (@?= Right (GrantSummary (Set.singleton ReadArticles) (OneArticle articleIdentifier) (Just expiry) Set.empty Nothing))

            -- SQLite reads the entries from the link on until a greater one follows, and this change makes the next entry a smaller one.
            [Only root] <- SQL.query_ connection "SELECT rootpage FROM sqlite_schema WHERE name = 'sqlite_autoindex_capability_permission_1'"
            bytes <- ByteString.readFile path
            let page = (root - 1) * 4096
                entry = toCapabilityBytes nextIdentifier <> "delete"
                offset = ByteString.length (fst (ByteString.breakSubstring entry (ByteString.drop page bytes)))
            ByteString.writeFile path (replaceByte (page + offset) 0 bytes)
            withFileAt path (`present` zeroToken) >>= (@?= Right (Left StoreCorrupt))
        ]
  where
    nextIdentifier = valid (parseCapabilityId "123e4567-e89b-42d3-a456-426614174009")
    corrupting mutations = forM_ mutations $ \mutation -> withLooseDatabase $ \connection -> do
        SQL.execute_ connection mutation
        result <- present connection goldenToken
        (mutation, result) @?= (mutation, Left StoreCorrupt)
    ownerSummary = GrantSummary everyPermission WholeCollection Nothing everyPermission Nothing
    everyPermission = Set.fromList [minBound .. maxBound]
    expiry = fromTimestamp 1

------------------------------------------------------------------------
-- Bearers and their hashes
------------------------------------------------------------------------

goldenToken, otherToken, zeroToken, ffToken :: Text
goldenToken = "v2.Ej5FZ-ibQtOkVkJmFBdAAA.AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8"
otherToken = "v2.Ej5FZ-ibQtOkVkJmFBdAAQ.AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8"
zeroToken = "v2.Ej5FZ-ibQtOkVkJmFBdAAA.AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
ffToken = "v2.Ej5FZ-ibQtOkVkJmFBdAAA.__________________________________________8"

-- | These hashes were computed without the tested code, over the specified prefix, the UUID bytes, and the secret.
goldenDigest, otherDigest, zeroDigest, ffDigest :: ByteString
goldenDigest = ByteString.pack [107, 18, 10, 209, 193, 206, 169, 58, 156, 28, 56, 130, 52, 91, 113, 24, 71, 105, 1, 75, 47, 246, 12, 29, 171, 181, 115, 70, 240, 171, 136, 81]
otherDigest = ByteString.pack [68, 17, 238, 58, 238, 223, 67, 57, 53, 76, 93, 21, 167, 221, 77, 146, 248, 60, 220, 130, 19, 170, 32, 30, 50, 4, 145, 0, 102, 197, 181, 188]
zeroDigest = ByteString.pack [221, 171, 236, 24, 2, 110, 188, 13, 113, 55, 73, 62, 88, 216, 148, 63, 237, 66, 5, 33, 25, 216, 86, 240, 157, 237, 79, 97, 141, 151, 237, 91]
ffDigest = ByteString.pack [152, 126, 107, 251, 119, 15, 135, 73, 219, 201, 150, 210, 135, 177, 27, 63, 34, 33, 14, 98, 162, 155, 214, 211, 252, 70, 28, 174, 244, 49, 34, 200]

bearerFor :: Text -> IO Bearer
bearerFor = requireJust . parseBearer

------------------------------------------------------------------------
-- Fixtures and database checks
------------------------------------------------------------------------

-- | What the grant of this bearer permits at the time zero.
present :: Connection -> Text -> IO (Either StoreError GrantSummary)
present connection token = do
    bearer <- bearerFor token
    describeGrant (newHolder connection bearer (pure (fromTimestamp 0))) >>= traverse requireUsable

withBearerDatabase :: CollectionId -> ByteString -> (Connection -> IO a) -> IO a
withBearerDatabase owner digest use = withEmptyDatabaseFor owner $ \_ _ connection -> do
    createSchema connection owner
    insertGrant connection rootFixture{storedTokenHash = digest}
    use connection

withLooseDatabase :: (Connection -> IO a) -> IO a
withLooseDatabase use = withBearerDatabase collection goldenDigest $ \connection -> do
    withoutForeignKeys connection $ mapM_ (SQL.execute_ connection) ["DROP TABLE capability_permission", "DROP TABLE capability"]
    SQL.execute_ connection "CREATE TABLE capability (id ANY, token_hash ANY, parent_id ANY, scope_article_id ANY, expires_at ANY, depth ANY, petname ANY, one_time ANY, additions_left ANY) STRICT"
    SQL.execute_ connection "CREATE TABLE capability_permission (capability_id ANY, permission ANY) STRICT"
    insertGrant connection rootFixture{storedTokenHash = goldenDigest}
    use connection

------------------------------------------------------------------------
-- Generated and changed tokens
------------------------------------------------------------------------

genParts :: Gen (ByteString, ByteString)
genParts = do
    raw <- ByteString.pack <$> vectorOf 16 arbitrary
    secret <- ByteString.pack <$> vectorOf 32 arbitrary
    let identifier = replaceByte 6 ((ByteString.index raw 6 .&. 0x0f) .|. 0x40) (replaceByte 8 ((ByteString.index raw 8 .&. 0x3f) .|. 0x80) raw)
    pure (identifier, secret)

encodeToken :: ByteString -> ByteString -> Text
encodeToken identifier secret = "v2." <> encode identifier <> "." <> encode secret
  where
    encode = decodeUtf8 . Base64.encodeUnpadded

replaceCharacter :: Int -> Char -> Text -> Text
replaceCharacter index char input = Text.take index input <> Text.singleton char <> Text.drop (index + 1) input
