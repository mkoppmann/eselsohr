{- |
Module      : Certificates
Description : Certificates of invented websites

The keys and the time in which the certificates are valid are fixed, so the tests need no files, no random numbers, and no current time.
'foreignCertificate' comes from an authority that nobody trusts, but that has the same name as 'authority'.
-}
module Certificates
    ( authority
    , unreadableAuthority
    , issued
    , siteCertificate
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

authority :: CertificateStore
authority = makeCertificateStore [sign authorityKey "Authority" authorityKey [extensionEncode True (ExtBasicConstraints True Nothing)]]

-- | An authority whose certificate fails as soon as its extensions are evaluated.
unreadableAuthority :: CertificateStore
unreadableAuthority = makeCertificateStore [sign authorityKey "Authority" authorityKey (error "unreadable")]

issued :: UTCTime
issued = UTCTime (fromGregorian 2026 6 1) 0

siteCertificate :: Credential
siteCertificate = websiteCertificate [AltNameDNS "site.example"]

websiteCertificate :: [AltName] -> Credential
websiteCertificate = signedBy authorityKey

foreignCertificate :: Credential
foreignCertificate = signedBy foreignKey [AltNameDNS "site.example"]

signedBy :: Word8 -> [AltName] -> Credential
signedBy signer names = (CertificateChain [certificate], PrivKeyEd25519 (secretKey websiteKey))
  where
    certificate = sign signer "Website" websiteKey [extensionEncode False (ExtSubjectAltName names)]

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

-- | Each number stands for a pair of keys.
authorityKey, foreignKey, websiteKey :: Word8
authorityKey = 1
foreignKey = 2
websiteKey = 3

secretKey :: Word8 -> Ed25519.SecretKey
secretKey = throwCryptoError . Ed25519.secretKey . ByteString.replicate 32

publicKey :: Word8 -> Ed25519.PublicKey
publicKey = Ed25519.toPublic . secretKey
