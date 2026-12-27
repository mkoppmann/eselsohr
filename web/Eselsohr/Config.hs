{- |
Module      : Eselsohr.Config
Description : Validated configuration from environment variables

* @ESELSOHR_DATA_DIR@ is the data directory and is required.
* @ESELSOHR_LISTEN@ is @host:port@, the path of a Unix socket, or @systemd@ for a socket that systemd passes, and defaults to @127.0.0.1:6979@.
* @ESELSOHR_PUBLIC_ORIGIN@ is the origin that printed URLs start with and is required.
* @ESELSOHR_COLLECTION_QUOTA@ is the number of articles at which a collection is full, and defaults to 5000.

'parseConfig' gets all 'ownVariables', because an unknown one is probably misspelled and therefore an error.
The data directory is used byte for byte, while all other values are texts, see 'settingText'.
A malformed value is an error too, never a reason to use the default.
'loadConfig' also requires that the data directory and its @collections@ directory exist.
It gets only the check of a directory, so it can do nothing else to the host.

The host of a listener isn’t resolved here.
The path of a socket is absolute and has at most 103 visible ASCII characters, because macOS accepts no longer ones, and @network@ cuts every character to one byte.

A t'PublicOrigin' is the configured text, which isn’t normalized: a lowercase scheme and host, an optional port, and nothing else.
Plain @http@ is accepted only for loopback hosts.
The host also has to be one that the URL of an article could have, because 'publicHost' is compared with the hosts of such URLs before a title is fetched.

A quota of zero is malformed, because it could mean no additions as well as no limit.

> parseListener "127.0.0.1:6979"
-}
module Eselsohr.Config
    ( -- * Configuration
      Config (..)
    , ownVariables
    , parseConfig
    , loadConfig
    , collectionsDirectory

      -- * Listener
    , Listener (..)
    , parseListener

      -- * Public origin
    , PublicOrigin
    , parsePublicOrigin
    , renderPublicOrigin
    , publicHost
    , bearerUrl

      -- * Collection quota
    , parseQuota

      -- * Texts and numbers
    , settingText
    , parsePositive

      -- * Errors
    , Variable (..)
    , ConfigError (..)
    , variableName
    , renderConfigError
    ) where

import Bluefin.Eff (Eff)
import Control.Monad (guard, unless)
import Data.Bifunctor (bimap, first)
import Data.ByteString.Short (fromShort)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Foldable (traverse_)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Eselsohr.Fetch.Visit (OwnHost, parseOwnHost)
import Eselsohr.Web.Route (bearerPath)
import Network.URI (isIPv4address, isIPv6address)
import Numeric.Natural (Natural)
import System.OsPath (OsPath, unsafeEncodeUtf, unsafeFromChar, (</>))
import System.OsString (OsString)
import System.OsString qualified as OsString
import System.OsString.Internal.Types (getOsString, getPosixString)
import Text.Read (readMaybe)

------------------------------------------------------------------------
-- Configuration
------------------------------------------------------------------------

data Config = Config
    { configDataDirectory :: OsPath
    , configListener :: Listener
    , configPublicOrigin :: PublicOrigin
    , configQuota :: Natural
    }
    deriving stock (Eq, Show)

-- | The variables among the entries of an environment whose names start with @ESELSOHR_@.
ownVariables :: [OsString] -> [(Text, OsString)]
ownVariables = filter (Text.isPrefixOf "ESELSOHR_" . fst) . map (bimap settingText (OsString.drop 1) . OsString.break (== unsafeFromChar '='))

parseConfig :: [(Text, OsString)] -> Either ConfigError Config
parseConfig variables = do
    traverse_ (Left . UnknownVariable) (find (`notElem` knownNames) (map fst variables))
    dataDirectory <- required DataDirectoryVariable >>= parseDataDirectory
    listener <- maybe (Right defaultListener) (parseListener . settingText) (value ListenVariable)
    origin <- required PublicOriginVariable >>= parsePublicOrigin . settingText
    quota <- maybe (Right defaultQuota) (parseQuota . settingText) (value QuotaVariable)
    pure (Config dataDirectory listener origin quota)
  where
    value variable = lookup (variableName variable) variables
    required variable = maybe (Left (MissingValue variable)) Right (value variable)

parseDataDirectory :: OsPath -> Either ConfigError OsPath
parseDataDirectory path
    | OsString.null path = Left (MalformedValue DataDirectoryVariable)
    | otherwise = Right path

loadConfig :: [(Text, OsString)] -> (OsPath -> Eff es Bool) -> Eff es (Either ConfigError Config)
loadConfig variables directoryExists = case parseConfig variables of
    Left err -> pure (Left err)
    Right config -> checkDirectories directoryExists config

checkDirectories :: (OsPath -> Eff es Bool) -> Config -> Eff es (Either ConfigError Config)
checkDirectories directoryExists config = do
    dataDirectory <- directoryExists (configDataDirectory config)
    collections <- directoryExists (collectionsDirectory config)
    pure $ case (dataDirectory, collections) of
        (False, _) -> Left MissingDataDirectory
        (True, False) -> Left MissingCollectionsDirectory
        (True, True) -> Right config

collectionsDirectory :: Config -> OsPath
collectionsDirectory config = configDataDirectory config </> unsafeEncodeUtf "collections"

------------------------------------------------------------------------
-- Listener
------------------------------------------------------------------------

data Listener
    = -- | A host, which has no brackets, and a port.
      PortListener Text Int
    | -- | The path of a Unix socket.
      SocketListener OsPath
    | -- | A socket that systemd opens and passes to the server.
      SystemdListener
    deriving stock (Eq, Show)

defaultListener :: Listener
defaultListener = PortListener "127.0.0.1" 6979

parseListener :: Text -> Either ConfigError Listener
parseListener input
    | input == "systemd" = Right SystemdListener
    | "/" `Text.isPrefixOf` input = if isSocketPath then Right (SocketListener (unsafeEncodeUtf (Text.unpack input))) else malformed
    | otherwise = maybe malformed Right (parsePortListener input)
  where
    malformed = Left (MalformedValue ListenVariable)
    isSocketPath = Text.length input <= 103 && Text.all (\c -> c > ' ' && c <= '~') input

parsePortListener :: Text -> Maybe Listener
parsePortListener input = do
    (host, rest) <- splitHost input
    guard (isIPv6Host host || isIPv4 host || isHostName (Text.toLower host))
    port <- Text.stripPrefix ":" rest >>= parsePort
    pure (PortListener (unbracket host) port)
  where
    unbracket host = fromMaybe host (Text.stripPrefix "[" host >>= Text.stripSuffix "]")

------------------------------------------------------------------------
-- Public origin
------------------------------------------------------------------------

-- | The configured text and its host.
data PublicOrigin = PublicOrigin Text OwnHost
    deriving stock (Eq, Show)

parsePublicOrigin :: Text -> Either ConfigError PublicOrigin
parsePublicOrigin input = do
    (secure, authority) <- maybe malformed Right (stripScheme input)
    (host, rest) <- maybe malformed Right (splitHost authority)
    unless (isLowerIPv6Host host || isIPv4 host || isHostName host) malformed
    unless (Text.null rest || isJust (Text.stripPrefix ":" rest >>= parsePort)) malformed
    unless (secure || isLoopback host) (Left InsecurePublicOrigin)
    PublicOrigin input <$> first (const InvalidPublicHost) (parseOwnHost host)
  where
    malformed = Left (MalformedValue PublicOriginVariable)
    stripScheme text = case Text.stripPrefix "https://" text of
        Just authority -> Just (True, authority)
        Nothing -> (False,) <$> Text.stripPrefix "http://" text
    isLowerIPv6Host host = isIPv6Host host && not (Text.any isAsciiUpper host)
    isLoopback host = host == "localhost" || host == "[::1]" || (isIPv4 host && Text.isPrefixOf "127." host)

renderPublicOrigin :: PublicOrigin -> Text
renderPublicOrigin (PublicOrigin origin _) = origin

-- | The host of Eselsohr itself, from which nothing is fetched.
publicHost :: PublicOrigin -> OwnHost
publicHost (PublicOrigin _ host) = host

-- | The URL that gives its holder what the bearer permits.
bearerUrl :: PublicOrigin -> Text -> Text
bearerUrl origin bearer = renderPublicOrigin origin <> bearerPath bearer

------------------------------------------------------------------------
-- Collection quota
------------------------------------------------------------------------

defaultQuota :: Natural
defaultQuota = 5000

parseQuota :: Text -> Either ConfigError Natural
parseQuota = maybe (Left (MalformedValue QuotaVariable)) Right . parsePositive

------------------------------------------------------------------------
-- Hosts and ports
------------------------------------------------------------------------

-- | Split a bracketed IPv6 host or a host without colons from the rest of an authority.
splitHost :: Text -> Maybe (Text, Text)
splitHost authority
    | Text.isPrefixOf "[" authority = do
        let (address, rest) = Text.breakOn "]" authority
        closing <- Text.stripPrefix "]" rest
        pure (address <> "]", closing)
    | otherwise = Just (Text.break (== ':') authority)

isIPv6Host :: Text -> Bool
isIPv6Host host = case Text.stripPrefix "[" host >>= Text.stripSuffix "]" of
    Just address -> isIPv6address (Text.unpack address)
    Nothing -> False

isIPv4 :: Text -> Bool
isIPv4 = isIPv4address . Text.unpack

-- | A lowercase DNS name whose last label is not numeric, so that it can’t be mistaken for an address.
isHostName :: Text -> Bool
isHostName host =
    not (Text.null host)
        && Text.length host <= 253
        && all validLabel (Text.splitOn "." host)
        && not (Text.all isDigit (Text.takeWhileEnd (/= '.') host))
  where
    validLabel label =
        not (Text.null label)
            && Text.length label <= 63
            && Text.all (\c -> isAsciiLower c || isDigit c || c == '-') label
            && not (Text.isPrefixOf "-" label || Text.isSuffixOf "-" label)

parsePort :: Text -> Maybe Int
parsePort text = do
    port <- parsePositive text
    guard (port <= 65535)
    pure (fromIntegral port)

------------------------------------------------------------------------
-- Texts and numbers
------------------------------------------------------------------------

-- | The text of a setting or an argument. What isn’t UTF-8 becomes U+FFFD, which none of the values that go through this function accepts.
settingText :: OsString -> Text
settingText = decodeUtf8Lenient . fromShort . getPosixString . getOsString

-- | A positive number without a sign or leading zeros.
parsePositive :: Text -> Maybe Natural
parsePositive text = do
    guard (Text.all isDigit text && not (Text.isPrefixOf "0" text))
    readMaybe (Text.unpack text)

------------------------------------------------------------------------
-- Errors
------------------------------------------------------------------------

data Variable = DataDirectoryVariable | ListenVariable | PublicOriginVariable | QuotaVariable
    deriving stock (Bounded, Enum, Eq, Show)

-- | Contains no configured value.
data ConfigError
    = UnknownVariable Text
    | MissingValue Variable
    | MalformedValue Variable
    | InsecurePublicOrigin
    | InvalidPublicHost
    | MissingDataDirectory
    | MissingCollectionsDirectory
    deriving stock (Eq, Show)

variableName :: Variable -> Text
variableName = \case
    DataDirectoryVariable -> "ESELSOHR_DATA_DIR"
    ListenVariable -> "ESELSOHR_LISTEN"
    PublicOriginVariable -> "ESELSOHR_PUBLIC_ORIGIN"
    QuotaVariable -> "ESELSOHR_COLLECTION_QUOTA"

knownNames :: [Text]
knownNames = map variableName [minBound .. maxBound]

renderConfigError :: ConfigError -> Text
renderConfigError = \case
    UnknownVariable name -> name <> " is not a variable of Eselsohr. It reads only these: " <> Text.intercalate ", " knownNames <> "."
    MissingValue variable -> variableName variable <> " is not set."
    MalformedValue DataDirectoryVariable -> "ESELSOHR_DATA_DIR must not be empty."
    MalformedValue ListenVariable -> "ESELSOHR_LISTEN must be host:port, such as 127.0.0.1:6979 or [::1]:6979, the absolute path of a Unix socket with at most 103 visible ASCII characters, or systemd for a socket that systemd passes."
    MalformedValue PublicOriginVariable ->
        "ESELSOHR_PUBLIC_ORIGIN must be a lowercase origin such as https://example.org, without a trailing slash, path, query, fragment, or user information."
    MalformedValue QuotaVariable -> "ESELSOHR_COLLECTION_QUOTA must be a positive whole number of articles such as 5000, without a sign, leading zeros, or separators."
    InsecurePublicOrigin -> "ESELSOHR_PUBLIC_ORIGIN must use https unless its host is localhost, 127.0.0.0/8, or [::1]."
    InvalidPublicHost -> "ESELSOHR_PUBLIC_ORIGIN must have a host that IDNA 2008 allows, so its name contains neither emoji, for example, nor a part such as ab--cd."
    MissingDataDirectory -> "ESELSOHR_DATA_DIR must name an existing directory."
    MissingCollectionsDirectory -> "ESELSOHR_DATA_DIR must contain an existing collections directory."
