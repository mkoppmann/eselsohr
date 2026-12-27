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
import Database.SQLite.Simple (Connection)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Capability (GrantSnapshot (..), Permission (..), Scope (..))
import Eselsohr.Id (CollectionId)
import Eselsohr.Link (OpeningValue (..))
import Eselsohr.Store (GrantSummary (..))
import Eselsohr.Store.SQLite.Articles (StoreError (..))
import Eselsohr.Store.SQLite.Bearer
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Grants (describeGrant)
import OwnedCollection
import SqliteFixtures
import Test.Tasty (TestTree, localOption, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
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
                bearer <- requireRight (parseBearer token)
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
                $ assertLeft InvalidBearer . parseBearer
        , testCase "unused bits must be zero in both fields" $ do
            forM_ ['B' .. 'P'] $ \char -> assertLeft InvalidBearer (parseBearer (replaceCharacter 24 char goldenToken))
            forM_ ['9', '-', '_'] $ \char -> assertLeft InvalidBearer (parseBearer (replaceCharacter 68 char goldenToken))
        , testCase "decoded UUID version and variant use domain validation" $ do
            forM_ [ByteString.replicate 16 0, replaceByte 6 0x12 collectionBytes, replaceByte 8 0xc4 collectionBytes] $ \identifier ->
                assertLeft InvalidBearer (parseBearer (encodeToken identifier (ByteString.replicate 32 1)))
        , testCase "oversized input is rejected before decoding" $
            await (evaluate (parseBearer (Text.replicate 1000000 "A"))) >>= assertLeft InvalidBearer
        , testCase "a bearer built from its parts renders the golden token and hash" $ do
            bearer <- requireRight (newBearer collection (ByteString.pack [0 .. 31]))
            renderBearer bearer @?= goldenToken
            bearerHash bearer @?= goldenDigest
            bearerCollection bearer @?= collection
        , testCase "a built bearer needs a 32-byte secret" $
            forM_ [0, 1, 31, 33, 64] $ \size ->
                assertLeft InvalidBearer (newBearer collection (ByteString.replicate size 7))
        , testCase "a bearer and a value always lead to the same opened bearer, which another implementation of HMAC confirms" $
            forM_ [(goldenToken, "JVvxiBpgUFaI0tt6VEHvLiNSl-PpjcXsc8Wt3lCCOPA"), (otherToken, "nA_muSq5gMswoNXOnW1nsz3eUNFeF-lIbwJEQD5QfYk")] $ \(token, secret) -> do
                bearer <- bearerFor token
                opened <- requireRight (openedBearer bearer (OpeningValue (ByteString.pack [0x20 .. 0x3f])))
                (renderBearer opened, bearerCollection opened) @?= (Text.dropWhileEnd (/= '.') token <> secret, bearerCollection bearer)
        , testCase "another value or bearer leads to another opened bearer" $ do
            bearers <- mapM bearerFor [goldenToken, zeroToken, ffToken, otherToken]
            let values = [OpeningValue (ByteString.replicate 32 byte) | byte <- [0, 1, 0xff]]
            opened <- requireRight (sequence [openedBearer bearer value | bearer <- bearers, value <- values])
            Set.size (Set.fromList (map (Text.takeWhileEnd (/= '.') . renderBearer) opened)) @?= 12
        , testCase "an opened bearer needs a value of 32 bytes" $
            forM_ [0, 1, 31, 33, 64] $ \size -> do
                bearer <- bearerFor goldenToken
                assertLeft InvalidBearer (openedBearer bearer (OpeningValue (ByteString.replicate size 7)))
        , localOption (QuickCheckTests 500) . testProperty "built bearers parse to the same token and hash" . forAll genParts $ \(identifier, secret) ->
            case fromCollectionBytes identifier of
                Left _ -> False
                Right owner -> case newBearer owner secret >>= \built -> (built,) <$> parseBearer (renderBearer built) of
                    Right (built, parsed) ->
                        renderBearer built == encodeToken identifier secret
                            && bearerHash parsed == bearerHash built
                            && bearerCollection parsed == owner
                    Left _ -> False
        , localOption (QuickCheckTests 500) . testProperty "generated UUIDv4 and secret bytes round trip" . forAll genParts $ \(identifier, secret) ->
            let token = encodeToken identifier secret
             in case (fromCollectionBytes identifier, parseBearer token) of
                    (Right expected, Right bearer) -> bearerCollection bearer == expected && renderBearer bearer == token
                    _ -> False
        ]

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
            insertGrant connection collection childFixture{storedGrant = (storedGrant childFixture){grantExpiresAt = Just expiry}, storedTokenHash = zeroDigest}
            present connection goldenToken >>= (@?= Right ownerSummary)
            present connection zeroToken >>= (@?= Right (GrantSummary (Set.singleton ReadArticles) (OneArticle collection articleIdentifier) (Just expiry) Set.empty Nothing))
        , testCase "an unknown bearer is denied before any permission is loaded" . withBearerDatabase collection goldenDigest $ \connection -> do
            SQL.execute_ connection "DROP TABLE capability_permission"
            present connection zeroToken >>= (@?= Left StoreDenied)
            present connection goldenToken >>= (@?= Left StoreFault)
        , testCase "a bearer is only valid for the collection in it" $
            withBearerDatabase collection goldenDigest $ \first -> withBearerDatabase otherCollection otherDigest $ \second -> do
                present first goldenToken >>= (@?= Right ownerSummary)
                present second otherToken >>= (@?= Right ownerSummary{summaryScope = WholeCollection otherCollection})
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
                ]
        ]
  where
    corrupting mutations = forM_ mutations $ \mutation -> withLooseDatabase $ \connection -> do
        SQL.execute_ connection mutation
        result <- present connection goldenToken
        (mutation, result) @?= (mutation, Left StoreCorrupt)
    ownerSummary = GrantSummary everyPermission (WholeCollection collection) Nothing everyPermission Nothing
    everyPermission = Set.fromList [minBound .. maxBound]
    expiry = fromTimestamp 1

------------------------------------------------------------------------
-- Fixtures and database checks
------------------------------------------------------------------------

-- | What the grant of this bearer permits at the time zero.
present :: Connection -> Text -> IO (Either StoreError GrantSummary)
present connection token = do
    bearer <- bearerFor token
    describeGrant connection bearer (pure (fromTimestamp 0)) >>= traverse requireUsable

withBearerDatabase :: CollectionId -> ByteString -> (Connection -> IO a) -> IO a
withBearerDatabase owner digest use = withEmptyDatabaseFor owner $ \_ _ connection -> do
    createSchema connection owner
    insertGrant connection owner (ownerFixture owner digest)
    use connection

withLooseDatabase :: (Connection -> IO a) -> IO a
withLooseDatabase use = withBearerDatabase collection goldenDigest $ \connection -> do
    SQL.execute_ connection "PRAGMA foreign_keys = OFF"
    SQL.execute_ connection "DROP TABLE capability_permission"
    SQL.execute_ connection "DROP TABLE capability"
    SQL.execute_ connection "CREATE TABLE capability (id ANY, token_hash ANY, parent_id ANY, scope_article_id ANY, expires_at ANY, depth ANY, petname ANY, one_time ANY, additions_left ANY) STRICT"
    SQL.execute_ connection "CREATE TABLE capability_permission (capability_id ANY, permission ANY) STRICT"
    SQL.execute_ connection "PRAGMA foreign_keys = ON"

    insertGrant connection collection (ownerFixture collection goldenDigest)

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
