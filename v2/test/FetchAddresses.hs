{- |
Module      : FetchAddresses
Description : Tests of the addresses that a fetch may connect to

'fetchAddressTests' compares the decision about single addresses with ranges that this module states by their first and last address, on both sides of each boundary and for generated addresses.
Further groups cover IPv6 addresses that contain an IPv4 address, metadata services, the addresses of the server, and answers with several addresses.
-}
module FetchAddresses (fetchAddressTests) where

import Data.Bits (complement, shiftL, shiftR)
import Data.Either (isRight)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Word (Word16)
import Eselsohr.Fetch.Address
import Test.Tasty (TestTree, localOption, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck
    ( Gen
    , QuickCheckTests (..)
    , checkCoverage
    , choose
    , conjoin
    , counterexample
    , cover
    , elements
    , forAll
    , listOf
    , oneof
    , testProperty
    , (===)
    )

fetchAddressTests :: TestTree
fetchAddressTests =
    localOption (QuickCheckTests 2000) $
        testGroup
            "Addresses of a fetch"
            [ boundaryTests
            , testProperty "a generated address is accepted outside of the refused ranges only" . checkCoverage . forAll genAddress $ \address ->
                cover 20 (isRefused address) "refused" . cover 20 (not (isRefused address)) "accepted" $
                    accepts address === not (isRefused address)
            , testProperty "an IPv6 address that contains an IPv4 address is refused" $ \high low ->
                conjoin [counterexample form (not (accepts (embed high low))) | (form, embed) <- embeddings]
            , testCase "public addresses are accepted" $ for_ publicAddresses $ \address -> (address, accepts address) @?= (address, True)
            , testCase "metadata services are refused" $ for_ metadataAddresses $ \address -> (address, accepts address) @?= (address, False)
            , serverTests
            , answerTests
            ]

-- | The decision about a host with only this address, on a server without a public address.
accepts :: Address -> Bool
accepts = acceptsAt [IPv4 10 0 0 1]

acceptsAt :: [Address] -> Address -> Bool
acceptsAt interfaces address = isRight (checkAnswer (ServerAddresses interfaces []) [address])

------------------------------------------------------------------------
-- Addresses of the server
------------------------------------------------------------------------

serverTests :: TestTree
serverTests =
    testGroup
        "addresses of the server"
        [ testCase "an IPv4 address of the server is refused, but not its neighbors" $ do
            acceptsAt server (IPv4 9 9 9 9) @?= False
            acceptsAt server (IPv4 9 9 9 8) @?= True
            acceptsAt server (IPv4 9 9 9 10) @?= True
        , testCase "every address of its IPv6 network is refused, but not those beside it" $ do
            acceptsAt server (IPv6 0x2a00 1 2 3 0 0 0 9) @?= False
            acceptsAt server (IPv6 0x2a00 1 2 3 0 0 0 0) @?= False
            acceptsAt server (IPv6 0x2a00 1 2 3 0xffff 0xffff 0xffff 0xffff) @?= False
            acceptsAt server (IPv6 0x2a00 1 2 2 0xffff 0xffff 0xffff 0xffff) @?= True
            acceptsAt server (IPv6 0x2a00 1 2 4 0 0 0 0) @?= True
        , testCase "an address of the server in its mapped form is refused as the IPv4 address" $
            for_ [ServerAddresses [mapped] [], ServerAddresses [] [mapped]] $ \own ->
                map (isRight . checkAnswer own . pure) [IPv4 9 9 9 8, IPv4 9 9 9 9, IPv4 9 9 9 10] @?= [True, False, True]
        , testCase "one of them beside a public address refuses the whole answer" $
            checkAnswer (ServerAddresses server []) [IPv4 1 1 1 1, IPv4 9 9 9 9] @?= Left NotPublic
        , testCase "an address of the public origin is refused, but not its neighbors" $
            for_ [IPv4 9 9 9 9, IPv6 0x2a00 1 2 3 0 0 0 9] $ \address ->
                [isRight (checkAnswer (ServerAddresses [] [IPv4 1 1 1 1, address]) [other]) | other <- address : neighbors address] @?= [False, True, True]
        , testProperty "a generated address is refused beside the server only" . checkCoverage . forAll genServerAndAddress $ \(own, address) ->
            cover 20 (accepts address && sameNetwork own address) "beside the server" . cover 20 (accepts address && not (sameNetwork own address)) "elsewhere" $
                acceptsAt [IPv4 10 0 0 1, own] address === (accepts address && not (sameNetwork own address))
        ]
  where
    sameNetwork own address = case (own, address) of
        (IPv6{}, IPv6{}) -> number own `div` (1 `shiftL` 64) == number address `div` (1 `shiftL` 64)
        _ -> own == address
    genServerAndAddress = do
        own <- elements publicAddresses
        address <- oneof [elements publicAddresses, pure own, fromNumber own . (number own +) <$> choose (-3, 3), fromNumber own . (number own +) <$> choose (-(1 `shiftL` 65), 1 `shiftL` 65)]
        pure (own, address)
    server = [IPv4 192 168 1 2, IPv4 9 9 9 9, IPv6 0x2a00 1 2 3 0 0 0 9]
    mapped = IPv6 0 0 0 0 0 0xffff 0x0909 0x0909

------------------------------------------------------------------------
-- Answers
------------------------------------------------------------------------

answerTests :: TestTree
answerTests =
    testGroup
        "answers"
        [ testCase "no address" $ checkAnswer (ServerAddresses [] []) [] @?= Left NoAddress
        , testProperty "an answer is accepted unchanged, or refused if one of its addresses is" . checkCoverage . forAll genAnswer $ \answer ->
            cover 10 (length answer > 1 && not (any isRefused answer)) "several accepted" . cover 10 (any isRefused answer && not (all isRefused answer)) "mixed" $
                fmap (map publicAddress . toList) (checkAnswer (ServerAddresses [] []) (NonEmpty.toList answer))
                    === if any isRefused answer then Left NotPublic else Right (NonEmpty.toList answer)
        ]
  where
    genAnswer = (NonEmpty.:|) <$> member <*> listOf member
    member = oneof [genAddress, elements publicAddresses, elements publicAddresses, elements publicAddresses]

------------------------------------------------------------------------
-- Ranges
------------------------------------------------------------------------

boundaryTests :: TestTree
boundaryTests =
    testGroup
        "boundaries"
        [ testCase name . for_ (first : final : concatMap neighbors [first, final]) $ \address ->
            (address, accepts address) @?= (address, not (isRefused address))
        | (name, first, final) <- refusedRanges
        ]

isRefused :: Address -> Bool
isRefused address = or [first <= address && address <= final | (_, first, final) <- refusedRanges]

-- | The refused addresses, by the first and the last of each range.
refusedRanges :: [(String, Address, Address)]
refusedRanges =
    [ ("0.0.0.0/8", IPv4 0 0 0 0, IPv4 0 255 255 255)
    , ("10.0.0.0/8", IPv4 10 0 0 0, IPv4 10 255 255 255)
    , ("100.64.0.0/10", IPv4 100 64 0 0, IPv4 100 127 255 255)
    , ("127.0.0.0/8", IPv4 127 0 0 0, IPv4 127 255 255 255)
    , ("168.63.129.16", IPv4 168 63 129 16, IPv4 168 63 129 16)
    , ("169.254.0.0/16", IPv4 169 254 0 0, IPv4 169 254 255 255)
    , ("172.16.0.0/12", IPv4 172 16 0 0, IPv4 172 31 255 255)
    , ("192.0.0.0/24", IPv4 192 0 0 0, IPv4 192 0 0 255)
    , ("192.0.2.0/24", IPv4 192 0 2 0, IPv4 192 0 2 255)
    , ("192.31.196.0/24", IPv4 192 31 196 0, IPv4 192 31 196 255)
    , ("192.52.193.0/24", IPv4 192 52 193 0, IPv4 192 52 193 255)
    , ("192.88.99.0/24", IPv4 192 88 99 0, IPv4 192 88 99 255)
    , ("192.168.0.0/16", IPv4 192 168 0 0, IPv4 192 168 255 255)
    , ("192.175.48.0/24", IPv4 192 175 48 0, IPv4 192 175 48 255)
    , ("198.18.0.0/15", IPv4 198 18 0 0, IPv4 198 19 255 255)
    , ("198.51.100.0/24", IPv4 198 51 100 0, IPv4 198 51 100 255)
    , ("203.0.113.0/24", IPv4 203 0 113 0, IPv4 203 0 113 255)
    , ("224.0.0.0/3", IPv4 224 0 0 0, IPv4 255 255 255 255)
    , ("below 2000::/3", IPv6 0 0 0 0 0 0 0 0, endingWithOnes [0x1fff])
    , ("2001::/23", IPv6 0x2001 0 0 0 0 0 0 0, endingWithOnes [0x2001, 0x1ff])
    , ("2001:db8::/32", IPv6 0x2001 0xdb8 0 0 0 0 0 0, endingWithOnes [0x2001, 0xdb8])
    , ("2002::/16", IPv6 0x2002 0 0 0 0 0 0 0, endingWithOnes [0x2002])
    , ("2620:4f:8000::/48", IPv6 0x2620 0x4f 0x8000 0 0 0 0 0, endingWithOnes [0x2620, 0x4f, 0x8000])
    , ("3fff::/20", IPv6 0x3fff 0 0 0 0 0 0 0, endingWithOnes [0x3fff, 0xfff])
    , ("above 2000::/3", IPv6 0x4000 0 0 0 0 0 0 0, endingWithOnes [])
    ]
  where
    endingWithOnes groups = ipv6 (take 8 (groups <> repeat 0xffff))

-- | The addresses directly before and after an address, as far as there are any.
neighbors :: Address -> [Address]
neighbors address = [fromNumber address value | value <- [number address - 1, number address + 1], value >= 0, value < limit]
  where
    limit = case address of
        IPv4{} -> 1 `shiftL` 32
        IPv6{} -> 1 `shiftL` 128

number :: Address -> Integer
number = \case
    IPv4 a b c d -> foldl' (\value group -> value * 256 + toInteger group) 0 [a, b, c, d]
    IPv6 a b c d e f g h -> foldl' (\value group -> value * 65536 + toInteger group) 0 [a, b, c, d, e, f, g, h]

-- | The address with this number, of the same kind as the given one; a number out of range wraps around.
fromNumber :: Address -> Integer -> Address
fromNumber kind value = case kind of
    IPv4{} -> IPv4 (group 24) (group 16) (group 8) (group 0)
    IPv6{} -> ipv6 [group offset | offset <- [112, 96 .. 0]]
  where
    group :: (Num a) => Int -> a
    group offset = fromInteger (value `shiftR` offset)

ipv6 :: [Word16] -> Address
ipv6 = \case
    [a, b, c, d, e, f, g, h] -> IPv6 a b c d e f g h
    groups -> error ("not an IPv6 address: " <> show groups)

------------------------------------------------------------------------
-- Test inputs
------------------------------------------------------------------------

publicAddresses :: [Address]
publicAddresses =
    [ IPv4 1 1 1 1
    , IPv4 8 8 8 8
    , IPv4 100 63 255 255
    , IPv4 172 32 0 0
    , IPv4 192 0 1 0
    , IPv4 198 20 0 0
    , IPv6 0x2001 0x4860 0x4860 0 0 0 0 0x8888
    , IPv6 0x2606 0x4700 0x4700 0 0 0 0 0x1111
    , IPv6 0x2a00 0x1450 0x4001 0x80b 0 0 0 0x200e
    ]

metadataAddresses :: [Address]
metadataAddresses =
    [ IPv4 169 254 169 254 -- most platforms
    , IPv4 169 254 170 2 -- containers of AWS
    , IPv4 100 100 100 200 -- Alibaba Cloud
    , IPv4 168 63 129 16 -- Azure
    , IPv4 192 0 0 192 -- Oracle Cloud
    , IPv6 0xfd00 0xec2 0 0 0 0 0 0x254 -- AWS
    , IPv6 0xfd20 0xce 0 0 0 0 0 0x254 -- Google Cloud
    ]

-- | The forms that contain an IPv4 address and can be recognized, which take the halves of this address.
embeddings :: [(String, Word16 -> Word16 -> Address)]
embeddings =
    [ ("mapped", IPv6 0 0 0 0 0 0xffff)
    , ("compatible", IPv6 0 0 0 0 0 0)
    , ("translated", IPv6 0 0 0 0 0xffff 0)
    , ("NAT64", IPv6 0x64 0xff9b 0 0 0 0)
    , ("local NAT64", IPv6 0x64 0xff9b 1 0 0 0)
    , ("6to4", \high low -> IPv6 0x2002 high low 0 0 0 0 1)
    , ("Teredo server", \high low -> IPv6 0x2001 0 high low 0 0 0 0)
    , ("Teredo client", \high low -> IPv6 0x2001 0 0 0 0 0 (complement high) (complement low))
    ]

-- | Any address, one in a refused range, or one near its boundaries.
genAddress :: Gen Address
genAddress =
    oneof
        [ fromNumber (IPv4 0 0 0 0) <$> choose (0, 1 `shiftL` 32 - 1)
        , fromNumber (IPv6 0 0 0 0 0 0 0 0) <$> choose (0, 1 `shiftL` 128 - 1)
        , fromNumber (IPv6 0 0 0 0 0 0 0 0) <$> choose (1 `shiftL` 125, 1 `shiftL` 126 - 1)
        , do
            (_, first, final) <- elements refusedRanges
            fromNumber first <$> choose (number first, number final)
        , do
            (_, first, final) <- elements refusedRanges
            boundary <- elements [first, final]
            distance <- choose (-300, 300)
            pure (fromNumber boundary (number boundary + distance))
        ]
