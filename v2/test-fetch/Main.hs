{- |
Module      : Main
Description : Test suite entry point for fetching

The tests need neither a name server nor another host.
They run one at a time, because some of them count the open descriptors of the process.
The variable @SSLKEYLOGFILE@ is set before the first test, since the TLS library reads it only once.
-}
module Main (main) where

import ConnectTests (connectTests)
import Data.Foldable (for_)
import HttpTests (httpTests)
import NetworkTests (networkTests)
import Suite (suiteMain)
import System.Environment (setEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (localOption, testGroup)
import Test.Tasty.Runners (NumThreads (..))

main :: IO ()
main = withSystemTempDirectory "eselsohr-fetch" $ \directory -> do
    let keyLog = directory </> "keys"
    setEnv "SSLKEYLOGFILE" keyLog
    for_ ["http_proxy", "https_proxy", "all_proxy", "HTTP_PROXY", "HTTPS_PROXY", "ALL_PROXY"] (`setEnv` "http://9.9.9.10:3128")
    suiteMain . localOption (NumThreads 1) $ testGroup "Fetch" [networkTests, connectTests keyLog, httpTests]
