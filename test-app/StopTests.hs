{- |
Module      : StopTests
Description : Tests of what happens to requests and connections when the server ends
-}
module StopTests (stopTests) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (bracket, tryJust)
import Control.Monad (forM_, forever, guard, replicateM)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.List (nub)
import Database (withConnection)
import Eselsohr.SQLite qualified as SQL
import Executable
import Network.Socket (close)
import RawHttp (Exchange (..), exchange, exchangeLate, request)
import RunningServer
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.IO.Error (isDoesNotExistError, isFullError, isResourceVanishedError)
import System.Posix.IO (FdOption (..), closeFd, fdToHandle, setFdOption)
import System.Posix.IO qualified as Posix
import System.Posix.Signals (sigINT, sigTERM)
import System.Process (CmdSpec (..), CreateProcess (..), StdStream (..), terminateProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

stopTests :: TestTree
stopTests =
    testGroup
        "Stopping the server"
        [ testCase "a running request gets its response, and the next server opens its collection" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            forM_ [("first", sigTERM, sigINT), ("second", sigINT, sigTERM)] $ \(name, one, other) -> do
                let addition = additionOf name
                    end process = do
                        added <- exchangeLate port (ownerPage owner <> "/add") (ByteString.length addition) $ do
                            signal one process
                            awaitRefusal port
                            -- The later signals change nothing.
                            addition <$ mapM_ (`signal` process) [one, other]
                        fmap exchangeStatus added @?= Just 303
                        waitForProcess process >>= (@?= ExitSuccess)
                endingWith end directory port
            page <- serving directory port (visit port owner)
            forM_ ["first", "second"] $ \name -> assertBool (Char8.unpack name <> " is missing") (name `ByteString.isInfixOf` exchangeBody page)
        , testCase "a request to a blocked collection gets the response of a busy one" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            let addition = additionOf "blocked"
                end process = do
                    added <- exchangeLate port (ownerPage owner <> "/add") (ByteString.length addition) (addition <$ signal sigTERM process)
                    fmap exchangeStatus added @?= Just 503
                    waitForProcess process >>= (@?= ExitSuccess)
            withConnection (storedPath directory owner) $ \connection -> do
                SQL.execute_ connection "BEGIN EXCLUSIVE"
                endingWith end directory port
        , testCase "an idle connection doesn’t delay the end by more than two seconds" . withData $ \directory -> do
            port <- freePort
            let end process = bracket (connecting port) close . const $ do
                    -- The server accepts connections in their order, so it has accepted the idle one before it answers this request.
                    _ <- exchange port (request "GET" "/" [] "")
                    terminateProcess process
                    timeout 3000000 (waitForProcess process) >>= (@?= Just ExitSuccess)
            endingWith end directory port
        , testCase "idle connections that take all places don’t delay the end either, while another one waits" . withData $ \directory -> do
            port <- freePort
            let end process = bracket (replicateM (places + 1) (connecting port)) (mapM_ close) . const $ do
                    -- Until then, the server has accepted as many of them as it can.
                    threadDelay 200000
                    terminateProcess process
                    timeout 3000000 (waitForProcess process) >>= (@?= Just ExitSuccess)
            endingWith end directory port
        , testCase "a request that doesn’t end is cancelled, also if the server waits for a free descriptor" . withData $ \directory -> do
            owner <- createOwner directory
            port <- freePort
            search <- getEnv "PATH"
            others <- newEmptyMVar
            let addition = additionOf "unfinished"
                end process = do
                    added <- exchangeLate port (ownerPage owner <> "/add") (ByteString.length addition) $ do
                        replicateM 100 (connecting port) >>= putMVar others
                        -- Until then, the server has accepted as many of them as it can.
                        threadDelay 200000
                        ByteString.dropEnd 1 addition <$ terminateProcess process
                    added @?= Nothing
                    takeMVar others >>= mapM_ close
                    waitForProcess process >>= (@?= ExitSuccess)
                limited command = command{cmdspec = ShellCommand "ulimit -n 64 && exec eselsohr serve"}
            (_, (output, errors)) <- servingAs directory (serverOn (loopbackAddress port)){serverVariables = [("PATH", search)], serverCommand = limited, serverEnd = end} (pure ())
            (output, nub (Char8.lines errors)) @?= ("", ["A request failed with an exception of type IOException."])
            stored <- withConnection (storedPath directory owner) (`SQL.query_` "SELECT count(*) FROM article")
            stored @?= [SQL.Only (0 :: Int)]
        , testCase "a server that waits for a reader of its messages ends too" . withData $ \directory -> do
            port <- freePort
            command <- executable [dataDirectory directory, publicOrigin, listenAddress (loopbackAddress port), authority directory] ["serve"]
            bracket Posix.createPipe (closeFd . fst) $ \(readEnd, writeEnd) -> do
                -- The server would otherwise hold both ends of its messages.
                setFdOption readEnd CloseOnExec True
                fill writeEnd
                errors <- fdToHandle writeEnd
                withCreateProcess command{std_err = UseHandle errors} $ \_ _ _ process -> do
                    within "the server did not start in time" (awaitListener port)
                    within "the server did not end in time" (stop process)
        ]
  where
    -- These tests are about the end: they get the process of a server that nobody has used yet, and have to end it.
    endingWith end directory port = servingOn directory (serverOn (loopbackAddress port)){serverEnd = end} (pure ())

    -- Write to a pipe until it takes no more bytes.
    fill writeEnd = do
        setFdOption writeEnd NonBlockingRead True
        forM_ [4096, 1] $ \size -> tryJust (guard . isFullError) (forever (Posix.fdWrite writeEnd (replicate size '.')))
        setFdOption writeEnd NonBlockingRead False

    awaitListener port = do
        connected <- tryJust (guard . isDoesNotExistError) (connecting port >>= close)
        either (\() -> threadDelay 1000 >> awaitListener port) pure connected

    -- The server resets a connection that waits to be accepted at the stop.
    awaitRefusal port = do
        connected <- tryJust (\err -> guard (isDoesNotExistError err || isResourceVanishedError err)) (connecting port >>= close)
        forM_ connected $ \() -> threadDelay 1000 >> awaitRefusal port
