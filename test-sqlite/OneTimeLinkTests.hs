{- |
Module      : OneTimeLinkTests
Description : Protected opening tests of one-time links

Most tests open the fifth link of 'grantTree', which has every permission on the collection, in a tree where nobody has opened it yet.
-}
module OneTimeLinkTests (oneTimeLinkTests) where

import Control.Monad (forM, forM_, void, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Base64.URL qualified as Base64
import Data.Foldable (toList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Database.SQLite.Simple (Connection (..), SQLData)
import Database.SQLite.Simple qualified as SQL
import Database.SQLite.Simple.Function (createFunction)
import Eselsohr.Capability
import Eselsohr.Link (LinkRequest (..), OpeningValue (..), mkAdditionLimit, renderOpeningValue)
import Eselsohr.Store (DescribedGrant (..), DescribedUnopened (..), GrantDescription (..), GrantSummary (..), IssuedLink (..), LinkList (..), ListedLink (..))
import Eselsohr.Store.SQLite.Articles (StoreError (..))
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerHash, openedBearer, parseBearer, renderBearer)
import Eselsohr.Store.SQLite.Codec
import Eselsohr.Store.SQLite.Delete (deleteCollection)
import Eselsohr.Store.SQLite.Descendants (listLinks, revokeLink)
import Eselsohr.Store.SQLite.Grants (describeGrant)
import Eselsohr.Store.SQLite.Holder (newHolder)
import Eselsohr.Store.SQLite.Links
import LinkTree
import SqliteFixtures
import System.Directory (removeFile)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))

oneTimeLinkTests :: TestTree
oneTimeLinkTests = testGroup "One-time links" [resultTests, repetitionTests, orderTests, failureTests]

------------------------------------------------------------------------
-- Results
------------------------------------------------------------------------

resultTests :: TestTree
resultTests =
    testGroup
        "Results"
        [ testCase "a link that nobody has opened shows only its deadline" . withUnopened $ \connection ->
            describeGrant (holderOf connection 5) >>= (@?= Right (UnopenedGrant (DescribedUnopened instant (later 60))))
        , testCase "a link that nobody has opened permits no other operation" $
            forM_ (("deletion of the collection", deleteCollection) : drop 1 everyRead <> everyWrite) $ \(name, operation) ->
                forM_ [Nothing, Just Opened, Just Unopened] $ \state -> withGrants (treeWith state 5) $ \connection -> do
                    result <- operation (holderOf connection 5)
                    let denied = state == Just Unopened || name == "deletion of the collection"
                    (name, state, result) @?= (name, state, if denied then Left StoreDenied else Right ())
        , testCase "an opening changes only the hash and the state of its grant" $
            forM_ [(5, treeWith (Just Unopened) 5), (7, treeWith (Just Unopened) 7), (4, chain)] $ \(number, grants) -> withGrants grants $ \connection -> do
                articles <- articleRows connection
                opened <- openLink (holderOf connection number) value >>= requireBearer
                storedGrants connection >>= assertSame [if isNumber number stored then (inState (Just Opened) stored){storedTokenHash = bearerHash opened} else stored | stored <- grants]
                articleRows connection >>= (@?= articles)
        , testCase "the new bearer has the grant of the link, and the previous one is denied everything" . withUnopened $ \connection -> do
            opened <- openLink (holderOf connection 5) value >>= requireBearer
            describeGrant (newHolder connection opened (pure instant)) >>= (@?= Right (UsableGrant (DescribedGrant instant (GrantSummary everyPermission WholeCollection (Just (later 60)) everyPermission Nothing))))
            describeGrant (newHolder connection opened (pure (later 60))) >>= (@?= Left StoreDenied)
            forM_ (("deletion", deleteCollection) : everyRead <> everyWrite) $ \(name, operation) -> do
                result <- operation (holderOf connection 5)
                (name, result) @?= (name, Left StoreDenied)
        , testCase "only a valid link that nobody has opened can be opened"
            $ forM_
                [ (1, treeWith Nothing 5)
                , (2, treeWith (Just Unopened) 5)
                , (5, treeWith Nothing 5)
                , (5, treeWith (Just Opened) 5)
                , (4, treeWith (Just Unopened) 4) -- It has expired.
                , (8, treeWith (Just Unopened) 5) -- It doesn’t exist.
                , (4, take 2 chain <> map (inState (Just Unopened)) (drop 2 chain)) -- It is below an unopened one.
                ]
            $ \(number, grants) -> withGrants grants $ \connection -> do
                openLink (holderOf connection number) value >>= (@?= Left StoreDenied)
                openedLink (holderOf connection number) value >>= (@?= Left StoreDenied)
                storedGrants connection >>= assertSame grants
        , testCase "a requested one-time link is unopened, and permits once it is opened what the issuer was told" . withTree $ \connection ->
            forM_ (zip [1, 2] [LinkRequest everyPermission, LinkRequest (Set.singleton ReadArticles)]) $ \(issuer, request) -> do
                let generate count = pure (ByteString.replicate count (0x30 + fromIntegral issuer))
                IssuedLink text _ grant <- issueLink (holderOf connection issuer) linkLimits generate (request (requestedScope readRequest) (requestedLifetime readRequest) (Just (named "Phone")) True (Just (valid (mkAdditionLimit 3)))) >>= requireIssued
                sent <- requireJust (parseBearer text)
                expiry <- maybe (fail "the link never expires") pure (summaryExpiresAt grant)
                describeGrant (newHolder connection sent (pure instant)) >>= (@?= Right (UnopenedGrant (DescribedUnopened instant expiry)))

                opened <- openLink (newHolder connection sent (pure instant)) value >>= requireBearer
                describeGrant (newHolder connection opened (pure instant)) >>= (@?= Right (UsableGrant (DescribedGrant instant grant)))
                summaryAdditionsLeft grant @?= if issuer == 1 then Just 3 else Nothing
        , testCase "the file contains the new hash, but neither the new secret nor the value" . withUnopened $ \connection -> do
            opened <- openLink (holderOf connection 5) value >>= requireBearer
            let secret = secretOf opened
                values = [bearerHash opened, secret, Base64.encodeUnpadded secret, openingBytes value, encodeUtf8 (renderOpeningValue value)]
            contents <- databasePath connection >>= ByteString.readFile
            map (`ByteString.isInfixOf` contents) values @?= [True, False, False, False, False]
        ]
  where
    -- A chain down to depth three, in which nobody has opened the last link.
    chain =
        [ownerLink]
            <> [atDepth 1 (link 1 2), atDepth 2 (link 2 3), inState (Just Unopened) (atDepth 3 (link 3 4))]
    link parent number = grantBelow parent number everyPermission WholeCollection 90 (Just "Tablet")

------------------------------------------------------------------------
-- Repetitions
------------------------------------------------------------------------

repetitionTests :: TestTree
repetitionTests =
    testGroup
        "Repetitions"
        [ testCase "only the value of the opening leads to the new bearer again, as long as this is valid" . withUnopened $ \connection -> do
            openedLink (holderOf connection 5) value >>= (@?= Left StoreDenied)
            opened <- openLink (holderOf connection 5) value >>= requireBearer
            stored <- storedGrants connection

            forM_ [value, otherValue] $ openLink (holderOf connection 5) >=> (@?= Left StoreDenied)
            openLink (newHolder connection opened (pure instant)) value >>= (@?= Left StoreDenied)
            forM_ [1, 2 :: Int] $ \_ -> openedLink (newHolder connection (bearerOf 5) (pure (later 59))) value >>= (@?= Right (renderBearer opened))
            openedLink (holderOf connection 5) otherValue >>= (@?= Left StoreDenied)
            openedLink (newHolder connection opened (pure instant)) value >>= (@?= Left StoreDenied)
            openedLink (newHolder connection (bearerOf 5) (pure (later 60))) value >>= (@?= Left StoreDenied)
            storedGrants connection >>= assertSame stored

            revokeLink (holderOf connection 2) (identifierOf 5) >>= (@?= Right ())
            openedLink (holderOf connection 5) value >>= (@?= Left StoreDenied)
        , testCase "no value for another link makes a used one work again" $ do
            let links = [2 .. 8]
                unopened = [inState (Just Unopened) (grantBelow 1 number everyPermission WholeCollection 90 Nothing) | number <- links]
            withGrants ([ownerLink] <> unopened) $ \connection -> do
                first' <- openLink (holderOf connection 2) value >>= requireBearer
                let used = bearerOf 2
                    chosen = [value, OpeningValue (secretOf used), OpeningValue (secretOf first'), OpeningValue (bearerHash used), OpeningValue (ByteString.replicate 32 0), OpeningValue (secretOf (bearerOf 8))]
                others <- forM (zip (drop 1 links) chosen) $ \(number, opening) -> openLink (holderOf connection number) opening >>= requireBearer

                forM_ links $ \number -> describeGrant (holderOf connection number) >>= (@?= Left StoreDenied)
                forM_ (first' : others) $ \opened -> describeGrant (newHolder connection opened (pure instant)) >>= requireRight >>= requireUsable
                Set.size (Set.fromList (map renderBearer (first' : others))) @?= length links
        ]

------------------------------------------------------------------------
-- Other connections
------------------------------------------------------------------------

orderTests :: TestTree
orderTests =
    testGroup
        "Order with other operations"
        [ testCase "of two openings, the second one waits and is denied" $
            forM_ [(value, True), (otherValue, False)] $ \(second, same) -> withUnopened $ \connection -> do
                (opened, denied) <- withAnother connection $ \other ->
                    interleaved (\hold -> openLink (pausedBy (holderOf connection 5) hold) value) (openLink (holderOf other 5) second)
                denied @?= Left StoreDenied
                expected <- requireBearer opened
                storedGrants connection >>= (@?= [bearerHash expected]) . map storedTokenHash . filter (isNumber 5)
                openedLink (holderOf connection 5) second >>= (@?= if same then opened else Left StoreDenied)
        , testCase "an opening that waits for the end of its link is denied"
            $ forM_
                [ ("revocation", \owner -> revokeLink owner (identifierOf 5))
                , ("revocation of the parent", \owner -> revokeLink owner (identifierOf 2))
                , ("deletion of the collection", deleteCollection)
                ]
            $ \(name, end) -> withUnopened $ \connection -> do
                result <- withAnother connection $ \other -> interleaved (end . pausedBy (holderOf connection 1)) (openLink (holderOf other 5) value)
                (name, result) @?= (name :: String, (Right (), Left StoreDenied))
                assertEnded connection
        , testCase "a revocation that waits for an opening ends the new link" $
            forM_ [(2, 5), (1, 2)] $ \(actor, target) -> withUnopened $ \connection -> do
                (opened, revoked) <- withAnother connection $ \other ->
                    interleaved (\hold -> openLink (pausedBy (holderOf other 5) hold) value) (revokeLink (holderOf connection actor) (identifierOf target))
                void (requireBearer opened)
                revoked @?= Right ()
                assertEnded connection
        , testCase "a link that was opened after a list was loaded can be revoked from this list" . withUnopened $ \connection -> do
            entries <- concatMap toList . listedLinks <$> (listLinks (holderOf connection 2) >>= requireRight)
            [target] <- pure [linkId entry | entry <- entries, linkOneTime entry == Just Unopened]
            opened <- openLink (holderOf connection 5) value >>= requireBearer
            void (describeGrant (newHolder connection opened (pure instant)) >>= requireRight >>= requireUsable)
            revokeLink (holderOf connection 2) target >>= (@?= Right ())
            assertEnded connection
        ]
  where
    assertEnded :: Connection -> Assertion
    assertEnded connection = do
        opened <- requireJust (openedBearer (bearerOf 5) value)
        forM_ [bearerOf 5, opened] $ \bearer -> describeGrant (newHolder connection bearer (pure instant)) >>= (@?= Left StoreDenied)
        openedLink (holderOf connection 5) value >>= (@?= Left StoreDenied)

------------------------------------------------------------------------
-- Failures
------------------------------------------------------------------------

failureTests :: TestTree
failureTests =
    testGroup
        "Failures"
        [ testCase "an opening that was stored although its commit reported an error is found again" . withUnopened $ \connection -> do
            -- Removing the journal is the last step of a commit.
            path <- databasePath connection
            createFunction connection "remove_journal" (0 <$ removeFile (path <> "-journal") :: IO Int) >>= requireRight
            afterOpening connection "SELECT remove_journal()"
            openLink (holderOf connection 5) value >>= (@?= Left StoreUnconfirmed)

            opened <- openedLink (holderOf connection 5) value >>= requireBearer
            void (describeGrant (newHolder connection opened (pure instant)) >>= requireRight >>= requireUsable)
            describeGrant (holderOf connection 5) >>= (@?= Left StoreDenied)
        , testCase "an opening that changes no link is corruption" . withUnopened $ \connection -> do
            stored <- storedGrants connection
            -- A damaged index has the same effect as this trigger.
            SQL.execute_ connection "CREATE TRIGGER unopened BEFORE UPDATE OF token_hash ON capability BEGIN SELECT RAISE(IGNORE); END"
            openLink (holderOf connection 5) value >>= (@?= Left StoreCorrupt)
            storedGrants connection >>= assertSame stored
            assertAutocommit connection
        , testCase "a value with a wrong number of bytes opens nothing" . withUnopened $ \connection -> do
            stored <- storedGrants connection
            forM_ [0, 31, 33] $ \count -> forM_ [openLink, openedLink] $ \operation ->
                operation (holderOf connection 5) (OpeningValue (ByteString.replicate count 7)) >>= (@?= Left StoreFault)
            storedGrants connection >>= assertSame stored
        ]
  where
    afterOpening connection action = SQL.execute_ connection ("CREATE TEMP TRIGGER after_opening AFTER UPDATE ON main.capability BEGIN " <> action <> "; END")

------------------------------------------------------------------------
-- Fixtures
------------------------------------------------------------------------

withUnopened :: (Connection -> IO a) -> IO a
withUnopened = withGrants (treeWith (Just Unopened) 5)

value, otherValue :: OpeningValue
value = OpeningValue (ByteString.pack [0x40 .. 0x5f])
otherValue = OpeningValue (ByteString.pack [0x60 .. 0x7f])

requireBearer :: Either StoreError Text -> IO Bearer
requireBearer result = requireRight result >>= requireJust . parseBearer

secretOf :: Bearer -> ByteString
secretOf = valid . Base64.decodeUnpadded . encodeUtf8 . Text.takeWhileEnd (/= '.') . renderBearer

articleRows :: Connection -> IO [[[SQLData]]]
articleRows connection = mapM (SQL.query_ connection) ["SELECT rowid, * FROM article", "SELECT * FROM article_tag"]
