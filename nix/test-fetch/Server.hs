{- |
Module      : Main
Description : The server with the handler that fetches titles

The executable can’t fetch titles yet, so this program takes its place in @nix/test-fetch.nix@.
It reads the same configuration and uses the same clock, random generator, and network of the operating system.

> eselsohr-fetching AUTHORITIES OWN-HOST
-}
module Main (main) where

import Bluefin.IO (effIO, runEff)
import Crypto.Random.Entropy (getEntropy)
import Data.Text qualified as Text
import Data.Time (getCurrentTime)
import Data.X509.CertificateStore (readCertificateStore)
import Eselsohr.Config (Config (..), collectionsDirectory, loadConfig)
import Eselsohr.Fetch.Connect (newConnector)
import Eselsohr.Fetch.Http (publicWeb)
import Eselsohr.Fetch.Network (systemNetwork)
import Eselsohr.Fetch.Visit (parseOwnHost)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.SQLite.Open (mkCollectionDirectory)
import Eselsohr.Web.Server (serve, writeMessage)
import System.Directory (doesDirectoryExist)
import System.Environment (getArgs, lookupEnv)
import System.IO (stderr)

main :: IO ()
main = do
    [authorities, host] <- getArgs
    Right own <- pure (parseOwnHost (Text.pack host))
    Just trusted <- readCertificateStore authorities
    Right config <- runEff $ \io -> loadConfig (effIO io . lookupEnv) (effIO io . doesDirectoryExist)
    Right directory <- mkCollectionDirectory (collectionsDirectory config)

    connector <- newConnector systemNetwork trusted getCurrentTime
    serve config (CollectionHost directory getCurrentTime getEntropy (configQuota config)) (Just (\io -> publicWeb io connector own)) (writeMessage stderr)
