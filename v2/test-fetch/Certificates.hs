{- |
Module      : Certificates
Description : Certificates of invented websites

'websiteCertificate' issues a certificate for the names of a website, which 'authority' signs, and 'foreignCertificate' the same one, signed by an authority that nobody trusts but that has the same name.
All of them are valid during 'issued' and the day after it, and all keys are fixed, so the tests need no files, no random numbers, and no current time.
-}
module Certificates
    ( authority
    , unreadableAuthority
    , issued
    , websiteCertificate
    , foreignCertificate
    ) where

import Crypto.Error (throwCryptoError)
import Crypto.PubKey.Ed25519 qualified as Ed25519
import Data.ByteArray (convert)
import Data.ByteString qualified as ByteString
import Data.Hourglass (Date (..), DateTime (..), Month (..), TimeOfDay (..))
import Data.Time (UTCTime (..), fromGregorian)
import Data.Word (Word8)
import Data.X509
import Data.X509.CertificateStore (CertificateStore, makeCertificateStore)
import Network.TLS (Credential)

-- | The authority that the tests trust.
authority :: CertificateStore
authority = makeCertificateStore [authorityCertificate 1]

-- | An authority whose certificate fails as soon as its extensions are evaluated.
unreadableAuthority :: CertificateStore
unreadableAuthority = makeCertificateStore [sign 1 "Authority" 1 (error "unreadable")]

issued :: UTCTime
issued = UTCTime (fromGregorian 2026 6 1) 0

websiteCertificate :: [AltName] -> Credential
websiteCertificate = signedBy 1

foreignCertificate :: [AltName] -> Credential
foreignCertificate = signedBy 2

signedBy :: Word8 -> [AltName] -> Credential
signedBy signer names = (CertificateChain [certificate], PrivKeyEd25519 (secretKey 3))
  where
    certificate = sign signer "Website" 3 [extensionEncode False (ExtSubjectAltName names)]

authorityCertificate :: Word8 -> SignedCertificate
authorityCertificate key = sign key "Authority" key [extensionEncode True (ExtBasicConstraints True Nothing)]

-- | Let the authority with the first key certify the second one.
sign :: Word8 -> ASN1CharacterString -> Word8 -> [ExtensionRaw] -> SignedCertificate
sign signer subject key extensions = fst (objectToSignedExact signature certificate)
  where
    signature bytes = (convert (Ed25519.sign (secretKey signer) (publicKey signer) bytes), algorithm, ())
    algorithm = SignatureALG_IntrinsicHash PubKeyALG_Ed25519
    certificate =
        Certificate
            { certVersion = 2 -- This means version 3.
            , certSerial = toInteger key
            , certSignatureAlg = algorithm
            , certIssuerDN = name "Authority"
            , certValidity = (day 1, day 2)
            , certSubjectDN = name subject
            , certPubKey = PubKeyEd25519 (publicKey key)
            , certExtensions = Extensions (Just extensions)
            }
    name text = DistinguishedName [([2, 5, 4, 3], text)] -- The common name.
    day number = DateTime (Date 2026 June number) (TimeOfDay 0 0 0 0)

secretKey :: Word8 -> Ed25519.SecretKey
secretKey = throwCryptoError . Ed25519.secretKey . ByteString.replicate 32

publicKey :: Word8 -> Ed25519.PublicKey
publicKey = Ed25519.toPublic . secretKey
