{- |
Module      : UnixSocketTests
Description : Tests for what the path of a Unix socket can lead to

The tests put different files at a path, listen there, and check that only an abandoned socket is replaced.
"ExecutableTests" checks the mode of the socket and the messages of the server.
-}
module UnixSocketTests (unixSocketTests) where

import Control.Exception (IOException, bracket, bracketOnError, try)
import Data.Foldable (traverse_)
import Eselsohr.Web.UnixSocket (withUnixSocket)
import Foreign.C.Error (Errno (..), eCONNREFUSED)
import GHC.IO.Exception (ioe_errno)
import Network.Socket
import System.Directory (createDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Info (os)
import System.Posix.Files (createNamedPipe, createSymbolicLink, deviceID, fileID, fileMode, getSymbolicLinkStatus, ownerModes)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

unixSocketTests :: TestTree
unixSocketTests =
    testGroup
        "Unix socket"
        [ testCase "a free path" . withPath $ \path -> withUnixSocket path (const (reach path))
        , testCase "an abandoned socket is replaced" . withPath $ \path -> do
            abandon path
            withUnixSocket path (const (reach path))
        , testCase "a socket that someone listens on stays" . withPath $ \path ->
            withListener path 8 . const $ staysAt path >> reach path
        , testCase "a socket with too many waiting connections stays" . withPath $ \path ->
            withListener path 1 . const . bracket (fill path) (traverse_ close) . const $
                -- macOS refuses a further connection like one to an abandoned socket, so the server can’t tell them apart.
                if os == "darwin" then try (reach path) >>= assertBool "not refused" . either isRefused (const False) else staysAt path
        , testCase "a socket for datagrams stays" . withPath $ \path ->
            bracket (socket AF_UNIX Datagram defaultProtocol) close $ \other -> bind other (SockAddrUnix path) >> staysAt path
        , testCase "a directory stays" . withPath $ \path -> createDirectory path >> staysAt path
        , testCase "a named pipe stays" . withPath $ \path -> createNamedPipe path ownerModes >> staysAt path
        , testCase "links to a missing file and to an abandoned socket stay" . withPath $ \path -> do
            createSymbolicLink (path <> "-target") path
            staysAt path
            abandon (path <> "-target")
            staysAt path
            withUnixSocket (path <> "-target") (const (reach path))
        ]

withPath :: (FilePath -> IO a) -> IO a
withPath use = withSystemTempDirectory "eselsohr-socket" (use . (</> "socket"))

-- | Fail to listen at the path, and check that the same file is still there.
staysAt :: FilePath -> Assertion
staysAt path = do
    before <- identity
    listened <- try @IOException (withUnixSocket path (const (pure ())))
    either (const (pure ())) (const (assertFailure "the path was taken")) listened
    identity >>= (@?= before)
  where
    identity = (\status -> (deviceID status, fileID status, fileMode status)) <$> getSymbolicLinkStatus path

reach :: FilePath -> Assertion
reach path = connecting path >>= close

connecting :: FilePath -> IO Socket
connecting path = bracketOnError (socket AF_UNIX Stream defaultProtocol) close $ \client -> client <$ connect client (SockAddrUnix path)

isRefused :: IOException -> Bool
isRefused err = fmap Errno (ioe_errno err) == Just eCONNREFUSED

-- | Leave a socket at the path that nobody listens on.
abandon :: FilePath -> IO ()
abandon path = withListener path 1 (const (pure ()))

-- | Listen at the path without accepting a connection.
withListener :: FilePath -> Int -> (Socket -> IO a) -> IO a
withListener path waiting use =
    bracket (socket AF_UNIX Stream defaultProtocol) close $ \listener ->
        bind listener (SockAddrUnix path) >> listen listener waiting >> use listener

-- | Open connections until the socket accepts no further one.
fill :: FilePath -> IO [Socket]
fill path = try @IOException (connecting path) >>= either (const (pure [])) (\client -> (client :) <$> fill path)
