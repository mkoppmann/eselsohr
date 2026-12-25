{- |
Module      : Eselsohr.Fetch.Network
Description : The access to the network that fetching needs

A t'Network' holds the three actions with which "Eselsohr.Fetch.Connect" reaches a website: one resolves a host, one names the addresses of the server itself, and one opens a TCP connection.
'systemNetwork' contains those of the operating system, which the executable passes on.
Tests replace single actions, for example to record each connection or to lead it to a local listener.

An action reports a failure as an 'IOError', whose text can contain the host.

'openConnection' only takes a t'PublicAddress', so whoever holds a t'Network' can’t connect to an address that "Eselsohr.Fetch.Address" refuses.
'openAddress' is the same action without this restriction.
Only tests use it, because every listener that they can start has a local address, and the lint check keeps it out of the other modules.

> addresses <- resolveHost systemNetwork "example.org"
-}
module Eselsohr.Fetch.Network
    ( Network (..)
    , systemNetwork
    , openAddress
    ) where

import Control.Exception (bracket, bracketOnError, handleJust)
import Control.Monad (guard)
import Data.Maybe (fromMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Fetch.Address (Address (..), PublicAddress, publicAddress)
import Foreign.C.Error (Errno (..), eADDRNOTAVAIL, eAFNOSUPPORT, eHOSTUNREACH, eNETUNREACH)
import GHC.IO.Exception (ioe_errno)
import Network.Socket

data Network = Network
    { resolveHost :: Text -> IO [Address]
    {- ^ All addresses of the host of a URL, which can be a name or an address in any notation, and an IPv6 address in brackets.
    The action can take half a minute and doesn’t need to be interruptible.
    -}
    , serverAddressesFor :: Address -> IO [Address]
    {- ^ The addresses of the server that matter for a destination: the one from which it would connect, and the destination itself if it belongs to the server.
    There is none if the server has no route to the destination.
    -}
    , openConnection :: PublicAddress -> PortNumber -> IO Socket
    -- ^ Cancelling this action closes the socket.
    }

systemNetwork :: Network
systemNetwork =
    Network
        { resolveHost = resolveName
        , serverAddressesFor = \destination -> do
            source <- sourceAddress destination
            own <- isOwnAddress destination
            pure (maybeToList source <> [destination | own])
        , openConnection = openAddress . publicAddress
        }

-- | Ask the resolver of the system also about a literal address, because it accepts more notations than the usual one.
resolveName :: Text -> IO [Address]
resolveName host = do
    answers <- getAddrInfo (Just defaultHints{addrSocketType = Stream}) (Just (Text.unpack name)) Nothing
    -- An address of an unknown kind makes the answer empty, so that nothing overlooks it.
    pure (fromMaybe [] (traverse (fromSockAddr . addrAddress) answers))
  where
    name = fromMaybe host (Text.stripPrefix "[" host >>= Text.stripSuffix "]")

-- | The address from which the system connects to a destination, if it has a route.
sourceAddress :: Address -> IO (Maybe Address)
sourceAddress destination =
    recovering [eAFNOSUPPORT, eNETUNREACH, eHOSTUNREACH, eADDRNOTAVAIL] Nothing . withProbe destination $ \probe -> do
        -- This chooses a route and an address, but sends nothing.
        connect probe (toSockAddr destination 443)
        fromSockAddr <$> getSocketName probe

{- | Whether an address belongs to the server.

'sourceAddress' doesn’t tell this for the second address of an interface, because the system connects to it from the first one.
-}
isOwnAddress :: Address -> IO Bool
isOwnAddress address =
    recovering [eAFNOSUPPORT, eADDRNOTAVAIL] False . withProbe address $ \probe ->
        True <$ bind probe (toSockAddr address defaultPort)

-- | Return a value instead if the action fails with one of these errors, and pass on every other error.
recovering :: [Errno] -> a -> IO a -> IO a
recovering errors value = handleJust expected (const (pure value))
  where
    expected err = do
        code <- ioe_errno err
        guard (Errno code `elem` errors)

withProbe :: Address -> (Socket -> IO a) -> IO a
withProbe address = bracket (socket (family address) Datagram defaultProtocol) close

openAddress :: Address -> PortNumber -> IO Socket
openAddress address port =
    bracketOnError (socket (family address) Stream defaultProtocol) close $ \connection ->
        connection <$ connect connection (toSockAddr address port)

------------------------------------------------------------------------
-- Addresses of sockets
------------------------------------------------------------------------

family :: Address -> Family
family = \case
    IPv4{} -> AF_INET
    IPv6{} -> AF_INET6

toSockAddr :: Address -> PortNumber -> SockAddr
toSockAddr address port = case address of
    IPv4 a b c d -> SockAddrInet port (tupleToHostAddress (a, b, c, d))
    IPv6 a b c d e f g h -> SockAddrInet6 port 0 (tupleToHostAddress6 (a, b, c, d, e, f, g, h)) 0

fromSockAddr :: SockAddr -> Maybe Address
fromSockAddr = \case
    SockAddrInet _ address -> let (a, b, c, d) = hostAddressToTuple address in Just (IPv4 a b c d)
    SockAddrInet6 _ _ address _ -> let (a, b, c, d, e, f, g, h) = hostAddress6ToTuple address in Just (IPv6 a b c d e f g h)
    _ -> Nothing
