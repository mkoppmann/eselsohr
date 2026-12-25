{- |
Module      : NetworkTests
Description : Tests of the actions of the operating system

'networkTests' run the actions of 'systemNetwork' on this machine, without a name server and without a connection to another host.
-}
module NetworkTests (networkTests) where

import Control.Exception (IOException, bracket, bracket_, try)
import Data.Either (isLeft)
import Data.Foldable (for_, traverse_)
import Eselsohr.Fetch.Address (Address (..))
import Eselsohr.Fetch.Network
import Network.Socket
import Network.Socket.ByteString (recv)
import System.Posix.Resource (Resource (..), ResourceLimit (..), ResourceLimits (..), getResourceLimit, setResourceLimit)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Websites

networkTests :: TestTree
networkTests =
    testGroup
        "Network of the system"
        [ testCase "a literal address is resolved in every notation" $
            for_ literals $ \(host, address) -> do
                addresses <- resolveHost systemNetwork host
                (host, addresses) @?= (host, [address])
        , testCase "an address of an interface belongs to the server" $ do
            addresses <- serverAddressesFor systemNetwork loopback
            addresses @?= [loopback, loopback]
        , testCase "an address of another host doesn’t belong to the server" $
            for_ [IPv4 192 0 2 1, IPv6 0x2001 0xdb8 0 0 0 0 0 1] $ \address -> do
                addresses <- serverAddressesFor systemNetwork address
                assertBool (show addresses) (address `notElem` addresses)
        , testCase "an error that says nothing about the route isn’t taken for a missing one" $ do
            addresses <- withoutDescriptors (try @IOException (serverAddressesFor systemNetwork loopback))
            assertBool (show addresses) (isLeft addresses)
        , testCase "a connection reaches a listener" $
            withWebsite $ \port ->
                bracket (openAddress loopback port) close $ \connection -> do
                    received <- recv connection 100
                    received @?= greeting
        , testCase "a refused or cancelled connection leaves no descriptor open" $ do
            before <- openDescriptors
            port <- withWebsite pure
            refused <- try @IOException (openAddress loopback port)
            assertBool "connected to a closed port" (isLeft refused)
            withFullListener (timeout 50000 . openAddress loopback) >>= assertBool "connected to a full listener" . null
            after <- openDescriptors
            after @?= before
        ]
  where
    loopback = IPv4 127 0 0 1
    literals =
        [ ("127.0.0.1", loopback)
        , ("127.1", loopback)
        , ("2130706433", loopback)
        , ("0x7f000001", loopback)
        , ("0.0.0.0", IPv4 0 0 0 0)
        , ("[::1]", IPv6 0 0 0 0 0 0 0 1)
        , ("[2001:db8::a:b]", IPv6 0x2001 0xdb8 0 0 0 0 0xa 0xb)
        , ("[::ffff:127.0.0.1]", IPv6 0 0 0 0 0 0xffff 0x7f00 1)
        ]

-- | Run an action while the process can open no further file or socket.
withoutDescriptors :: IO a -> IO a
withoutDescriptors action = do
    limits <- getResourceLimit ResourceOpenFiles
    -- With a limit below the number of descriptors that it waits for, the runtime system would fail too.
    bracket_ (setResourceLimit ResourceOpenFiles limits{softLimit = ResourceLimit 100}) (setResourceLimit ResourceOpenFiles limits) $
        bracket occupy (traverse_ close) (const action)
  where
    occupy = try @IOException (socket AF_INET Datagram defaultProtocol) >>= either (const (pure [])) (\opened -> (opened :) <$> occupy)

-- | Use a port whose listener has so many waiting connections that the system lets a further one wait for an answer.
withFullListener :: (PortNumber -> IO a) -> IO a
withFullListener use =
    bracket (socket AF_INET Stream defaultProtocol) close $ \listener -> do
        bind listener (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
        listen listener 1
        port <- socketPort listener
        bracket (fill port) (traverse_ close) (const (use port))
  where
    -- A single slow connection only shows that the machine is busy.
    fill port = go (5 :: Int)
      where
        go attempts
            | attempts == 0 = pure []
            | otherwise = timeout 50000 (openAddress (IPv4 127 0 0 1) port) >>= maybe (go (attempts - 1)) (\connection -> (connection :) <$> go 5)
