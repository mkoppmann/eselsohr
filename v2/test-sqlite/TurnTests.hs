{- |
Module      : TurnTests
Description : Tests of the order of operations

'turnTests' starts operations that end only when the test lets them, and starts the next one only when the previous one waits, so their order doesn’t depend on a clock.
They check in which order the operations run, that none of them runs beside another one on the same collection, that a bearer never has a second place, and that a failed or cancelled operation gives back its place and its turn.
-}
module TurnTests (turnTests) where

import Control.Concurrent (ThreadId, forkFinally, killThread, yield)
import Control.Concurrent.MVar
import Control.Exception (AsyncException (..), SomeException, bracket, fromException, throwIO)
import Control.Monad (forM, forM_, unless, (>=>))
import Data.Bifunctor (first)
import Data.ByteString qualified as ByteString
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Data.Word (Word8)
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.Runtime.Turns
import Eselsohr.Store.SQLite.Bearer (Bearer, newBearer)
import GHC.Conc (BlockReason (..), ThreadStatus (..), threadStatus)
import SqliteFixtures
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

turnTests :: TestTree
turnTests =
    testGroup
        "Turns"
        [ testCase "the operations on one collection run one after another in the order in which they arrive" $ do
            turns <- newTurns patient
            runInOrder turns [bearer collection byte | byte <- [1 .. 5]] >>= (@?= [1 .. 5])
        , testCase "an operation waits for only one of each other bearer" $ do
            turns <- newTurns patient
            let other = bearer collection 1
                owner = bearer collection 2
            runInOrder turns [other, other, other, owner] >>= (@?= [1, 4, 2, 3])
        , testCase "operations on different collections don’t wait for each other" $ do
            turns <- newTurns patient
            whileRunning turns (bearer collection 1) $ \_ ->
                await (inTurn turns (bearer otherCollection 1) (pure ())) >>= (@?= Just ())
        , testCase "an operation without a place in time doesn’t run, and delays nobody" $ do
            turns <- newTurns 1
            let other = bearer collection 1
                owner = bearer collection 2
            waiting <- whileRunning turns other $ \_ -> do
                await (inTurn turns other (assertFailure "it ran")) >>= (@?= (Nothing :: Maybe ()))
                startWaiting turns owner (pure ())
            resultOf waiting >>= assertRan
            idle turns >>= assertBool "a place or a turn is left"
        , testCase "an operation that throws gives back its place and its turn" $ do
            turns <- newTurns patient
            let other = bearer collection 1
            release <- newEmptyMVar
            failing <- startWaiting turns other (takeMVar release >> throwIO CallbackFailure)
            later <- mapM (\holder -> startWaiting turns holder (pure ())) [other, bearer collection 2]

            putMVar release ()
            thrown <- resultOf failing
            first fromException thrown @?= Left (Just CallbackFailure)
            mapM_ (resultOf >=> assertRan) later
            idle turns >>= assertBool "a place or a turn is left"
        , testCase "a cancelled operation gives back what it holds, and leaves the order while it waits" $ do
            turns <- newTurns patient
            let other = bearer collection 1
                owner = bearer collection 2
            later <- whileRunning turns other $ \running -> do
                forPlace <- startWaiting turns other (assertFailure "it ran")
                forTurn <- startWaiting turns owner (assertFailure "it ran")
                forM_ [forPlace, forTurn] $ cancel >=> assertCancelled

                later <- mapM (\holder -> startWaiting turns holder (pure ())) [other, owner]
                cancel running >>= assertCancelled
                pure later
            mapM_ (resultOf >=> assertRan) later
            idle turns >>= assertBool "a place or a turn is left"
        ]
  where
    patient = 5000000

bearer :: CollectionId -> Word8 -> Bearer
bearer owner byte = valid (newBearer owner (ByteString.replicate 32 byte))

------------------------------------------------------------------------
-- Controlled operations
------------------------------------------------------------------------

data Operation = Operation ThreadId (MVar (Either SomeException (Maybe ())))

-- | Start an operation, and return once it waits for its place, its turn, or something in itself.
startWaiting :: Turns -> Bearer -> IO () -> IO Operation
startWaiting turns holder operation = do
    ended <- newEmptyMVar
    thread <- forkFinally (inTurn turns holder operation) (putMVar ended)
    await (awaitWaiting thread)
    pure (Operation thread ended)
  where
    awaitWaiting thread = do
        status <- threadStatus thread
        unless (status == ThreadBlocked BlockedOnMVar) (yield >> awaitWaiting thread)

-- | Run an action while an operation of the bearer holds the turn, and wait for its end afterward.
whileRunning :: Turns -> Bearer -> (Operation -> IO a) -> IO a
whileRunning turns holder use = do
    release <- newEmptyMVar
    bracket (startWaiting turns holder (takeMVar release)) (\running -> tryPutMVar release () >> resultOf running) use

-- | Start operations of these bearers, each one when the previous one waits, let them end, and return their numbers in the order in which they ran.
runInOrder :: Turns -> [Bearer] -> IO [Int]
runInOrder turns holders = do
    alone <- newMVar ()
    release <- newEmptyMVar
    ran <- newIORef []
    let operation number = do
            tryTakeMVar alone >>= assertBool "another operation is running" . isJust
            modifyIORef' ran (number :)
            readMVar release
            putMVar alone ()

    started <- forM (zip [1 ..] holders) $ \(number, holder) -> startWaiting turns holder (operation number)
    putMVar release ()
    mapM_ (resultOf >=> assertRan) started
    reverse <$> readIORef ran

resultOf :: Operation -> IO (Either SomeException (Maybe ()))
resultOf (Operation _ ended) = await (readMVar ended)

cancel :: Operation -> IO (Either SomeException (Maybe ()))
cancel operation@(Operation thread _) = await (killThread thread) >> resultOf operation

assertRan :: Either SomeException (Maybe ()) -> Assertion
assertRan = either throwIO (@?= Just ())

assertCancelled :: Either SomeException (Maybe ()) -> Assertion
assertCancelled = \case
    Left exception -> fromException exception @?= Just ThreadKilled
    Right _ -> assertFailure "the cancellation was lost"
