{- |
Module      : Eselsohr.Fetch.Address
Description : Which addresses belong to the public web

A URL doesn’t show whether it names a website, because any name can resolve to an internal address.
'checkAnswer' therefore decides about all addresses that a resolver returned for a host, and accepts them only together.
A refused address beside a public one shows that the host is internal, and its public address might be reachable from the server without passing a firewall.
A t'PublicAddress' only comes from this check, so a function that connects to nothing else can’t skip it.

An IPv6 address is public if it is a global unicast address outside of the special-purpose blocks, so every kind of address that this module doesn’t know is refused.
This refuses mapped, compatible, 6to4, and Teredo addresses and those of the two reserved prefixes for NAT64, whatever IPv4 address they contain.
An IPv4 address is public if it is in none of the refused blocks, because IPv4 has no range for global addresses.

Two kinds of internal hosts look public: IPv4 hosts that a network makes reachable under an IPv6 prefix of its own, and hosts of the operator with a public address, except for the server itself.

> checkAnswer server [IPv4 10 0 0 1] == Left NotPublic
> checkAnswer server [IPv4 9 9 9 9, IPv4 10 0 0 1] == Left NotPublic
-}
module Eselsohr.Fetch.Address
    ( Address (..)
    , PublicAddress
    , publicAddress
    , ServerAddresses (..)
    , AnswerRefusal (..)
    , checkAnswer
    ) where

import Data.Bits (shiftL, shiftR, (.|.))
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Word (Word16, Word8)

data Address
    = IPv4 Word8 Word8 Word8 Word8
    | IPv6 Word16 Word16 Word16 Word16 Word16 Word16 Word16 Word16
    deriving stock (Eq, Ord, Show)

newtype PublicAddress = PublicAddress Address
    deriving stock (Eq, Show)

publicAddress :: PublicAddress -> Address
publicAddress (PublicAddress address) = address

data ServerAddresses = ServerAddresses
    { interfaceAddresses :: [Address]
    -- ^ For IPv6, the rest of their @\/64@ networks is refused too.
    , originAddresses :: [Address]
    {- ^ The addresses of the host in the public origin, one of which a server behind NAT usually has.
    They can also belong to a proxy elsewhere, in whose network there are unrelated websites.
    -}
    }

-- | Why no address of an answer may be used.
data AnswerRefusal
    = NoAddress
    | -- | At least one address of the answer isn’t public or belongs to the server or its network.
      NotPublic
    deriving stock (Eq, Show)

checkAnswer :: ServerAddresses -> [Address] -> Either AnswerRefusal (NonEmpty PublicAddress)
checkAnswer server = maybe (Left NoAddress) (traverse checkAddress) . nonEmpty
  where
    checkAddress address
        | isPublic address && not (isServer address) = Right (PublicAddress address)
        | otherwise = Left NotPublic
    isServer address = any (address `isIn`) serverNetworks || address `elem` map unmapped (originAddresses server)
    serverNetworks = map (networkOf . unmapped) (interfaceAddresses server)

isPublic :: Address -> Bool
isPublic address = case address of
    IPv4{} -> not (any (address `isIn`) refusedIPv4)
    IPv6{} -> address `isIn` globalUnicast && not (any (address `isIn`) specialGlobalUnicast)

-- | The IPv4 address in a mapped one, the form in which an IPv6 socket names it.
unmapped :: Address -> Address
unmapped = \case
    IPv6 0 0 0 0 0 0xffff high low -> IPv4 (upper high) (lower high) (upper low) (lower low)
    address -> address
  where
    upper group = fromIntegral (group `shiftR` 8)
    lower = fromIntegral

networkOf :: Address -> Block
networkOf address = case address of
    IPv4{} -> address :/ 32
    IPv6{} -> address :/ 64

------------------------------------------------------------------------
-- Blocks
------------------------------------------------------------------------

data Block = Address :/ Int

isIn :: Address -> Block -> Bool
isIn address (start :/ prefix) = size == startSize && bits `shiftR` rest == startBits `shiftR` rest
  where
    (size, bits) = binary address
    (startSize, startBits) = binary start
    rest = startSize - prefix

binary :: Address -> (Int, Integer)
binary = \case
    IPv4 a b c d -> (32, join 8 [a, b, c, d])
    IPv6 a b c d e f g h -> (128, join 16 [a, b, c, d, e, f, g, h])
  where
    join :: (Integral group) => Int -> [group] -> Integer
    join width = foldl' (\value group -> value `shiftL` width .|. toInteger group) 0

{- | The special-purpose blocks of IPv4, multicast, and an address of a cloud platform.

The registry of IANA calls a few of these blocks globally reachable, but none of them is meant for websites.
<https://www.iana.org/assignments/iana-ipv4-special-registry/>
-}
refusedIPv4 :: [Block]
refusedIPv4 =
    [ IPv4 0 0 0 0 :/ 8 -- this network
    , IPv4 10 0 0 0 :/ 8 -- private
    , IPv4 100 64 0 0 :/ 10 -- shared by the customers of a provider, and metadata of Alibaba Cloud
    , IPv4 127 0 0 0 :/ 8 -- loopback
    , IPv4 168 63 129 16 :/ 32 -- services of Azure for its virtual machines, in a public block
    , IPv4 169 254 0 0 :/ 16 -- link-local, and metadata of most cloud platforms
    , IPv4 172 16 0 0 :/ 12 -- private
    , IPv4 192 0 0 0 :/ 24 -- protocol assignments, and metadata of Oracle Cloud
    , IPv4 192 0 2 0 :/ 24 -- documentation
    , IPv4 192 31 196 0 :/ 24 -- AS112
    , IPv4 192 52 193 0 :/ 24 -- multicast tunnels
    , IPv4 192 88 99 0 :/ 24 -- relays for 6to4
    , IPv4 192 168 0 0 :/ 16 -- private
    , IPv4 192 175 48 0 :/ 24 -- AS112
    , IPv4 198 18 0 0 :/ 15 -- benchmarks
    , IPv4 198 51 100 0 :/ 24 -- documentation
    , IPv4 203 0 113 0 :/ 24 -- documentation
    , IPv4 224 0 0 0 :/ 4 -- multicast
    , IPv4 240 0 0 0 :/ 4 -- reserved, and broadcast
    ]

globalUnicast :: Block
globalUnicast = IPv6 0x2000 0 0 0 0 0 0 0 :/ 3

{- | The special-purpose blocks inside of 'globalUnicast'.

<https://www.iana.org/assignments/iana-ipv6-special-registry/>
-}
specialGlobalUnicast :: [Block]
specialGlobalUnicast =
    [ IPv6 0x2001 0 0 0 0 0 0 0 :/ 23 -- protocol assignments, such as Teredo, which contains IPv4 addresses
    , IPv6 0x2001 0xdb8 0 0 0 0 0 0 :/ 32 -- documentation
    , IPv6 0x2002 0 0 0 0 0 0 0 :/ 16 -- 6to4, which contains IPv4 addresses
    , IPv6 0x2620 0x4f 0x8000 0 0 0 0 0 :/ 48 -- AS112
    , IPv6 0x3fff 0 0 0 0 0 0 0 :/ 20 -- documentation
    ]
