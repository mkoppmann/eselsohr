{- |
Module      : Eselsohr.Config
Description : Validated configuration from environment variables

A t'Config' holds the values that Eselsohr reads from environment variables:

* @ESELSOHR_DATA_DIR@ names the data directory and is required.
* @ESELSOHR_LISTEN@ names the listener as @host:port@, as the path of a Unix socket, or as @systemd@ for a socket that systemd passes, and defaults to @127.0.0.1:6979@.
* @ESELSOHR_PUBLIC_ORIGIN@ names the origin that printed URLs start with and is required.
* @ESELSOHR_COLLECTION_QUOTA@ is the number of articles at which a collection is full, and defaults to 5000.

'parseConfig' validates the variables that it receives, so it reads no environment itself.
Its caller passes every variable whose name starts with 'variablePrefix', because an unknown one is probably misspelled and therefore an error.
A value that is set but malformed is an error too, never a reason to use the default.
'loadConfig' parses the variables and then requires that the data directory and its @collections@ directory exist.
Its caller supplies the check of a directory, for which the executable passes @doesDirectoryExist@, so loading can do nothing else to the host.

A listener host is a name, a dotted IPv4 address, or an IPv6 address in brackets, and its port lies between 1 and 65535.
Names are not resolved here.
The path of a socket is absolute and consists of at most 103 visible ASCII characters, because macOS accepts no longer ones, and @network@ cuts every character to one byte.

A t'PublicOrigin' is the configured text exactly: a lowercase @http@ or @https@ scheme, a lowercase ASCII host name or IP literal, and an optional port.
It has no trailing slash, path, query, fragment, or user information, and it is not normalized.
Plain @http@ is accepted only for the loopback hosts @localhost@, @127.0.0.0/8@, and @[::1]@.
The host also has to be one that the URL of an article could have, because 'publicHost' is compared with the hosts of such URLs before a title is fetched.

A quota is a positive whole number of any size in decimal digits, without a sign, leading zeros, or separators.
Zero is malformed, because it could mean no additions as well as no limit.

> parseConfig [("ESELSOHR_DATA_DIR", "/srv/eselsohr"), ("ESELSOHR_PUBLIC_ORIGIN", "http://localhost:6979")]

'renderConfigError' names the variable and the expected form; errors carry no configured value.
-}
module Eselsohr.Config
    ( -- * Configuration
      Config (..)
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

      -- * Numbers
    , parsePositive

      -- * Errors
    , Variable (..)
    , ConfigError (..)
    , variableName
    , variablePrefix
    , renderConfigError
    ) where

import Bluefin.Eff (Eff)
import Control.Monad (guard, unless)
import Data.Bifunctor (first)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Foldable (traverse_)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Fetch.Visit (OwnHost, parseOwnHost)
import Network.URI (isIPv4address, isIPv6address)
import Numeric.Natural (Natural)
import System.FilePath ((</>))
import Text.Read (readMaybe)

------------------------------------------------------------------------
-- Configuration
------------------------------------------------------------------------

data Config = Config
    { configDataDirectory :: FilePath
    , configListener :: Listener
    , configPublicOrigin :: PublicOrigin
    , configQuota :: Natural
    }
    deriving stock (Eq, Show)

-- | Validate all variables with the prefix of Eselsohr, given by their names and values.
parseConfig :: [(String, String)] -> Either ConfigError Config
parseConfig variables = do
    traverse_ (Left . UnknownVariable) (find (`notElem` knownNames) (map (Text.pack . fst) variables))
    dataDirectory <- required DataDirectoryVariable >>= parseDataDirectory
    listener <- maybe (Right defaultListener) (parseListener . Text.pack) (value ListenVariable)
    origin <- required PublicOriginVariable >>= parsePublicOrigin . Text.pack
    quota <- maybe (Right defaultQuota) (parseQuota . Text.pack) (value QuotaVariable)
    pure (Config dataDirectory listener origin quota)
  where
    value variable = lookup (Text.unpack (variableName variable)) variables
    required variable = maybe (Left (MissingValue variable)) Right (value variable)

parseDataDirectory :: String -> Either ConfigError FilePath
parseDataDirectory path
    | null path = Left (MalformedValue DataDirectoryVariable)
    | otherwise = Right path

-- | Parse the variables, then require the data and collections directories.
loadConfig :: [(String, String)] -> (FilePath -> Eff es Bool) -> Eff es (Either ConfigError Config)
loadConfig variables directoryExists = case parseConfig variables of
    Left err -> pure (Left err)
    Right config -> checkDirectories directoryExists config

checkDirectories :: (FilePath -> Eff es Bool) -> Config -> Eff es (Either ConfigError Config)
checkDirectories directoryExists config = do
    dataDirectory <- directoryExists (configDataDirectory config)
    collections <- directoryExists (collectionsDirectory config)
    pure $ case (dataDirectory, collections) of
        (False, _) -> Left MissingDataDirectory
        (True, False) -> Left MissingCollectionsDirectory
        (True, True) -> Right config

-- | The directory holding the collection files, inside the data directory.
collectionsDirectory :: Config -> FilePath
collectionsDirectory config = configDataDirectory config </> "collections"

------------------------------------------------------------------------
-- Listener
------------------------------------------------------------------------

data Listener
    = -- | A host name or IP address without brackets, and a port.
      PortListener Text Int
    | -- | The path of a Unix socket.
      SocketListener FilePath
    | -- | A socket that systemd opens and passes to the server.
      SystemdListener
    deriving stock (Eq, Show)

defaultListener :: Listener
defaultListener = PortListener "127.0.0.1" 6979

parseListener :: Text -> Either ConfigError Listener
parseListener input
    | input == "systemd" = Right SystemdListener
    | "/" `Text.isPrefixOf` input = if isSocketPath then Right (SocketListener (Text.unpack input)) else malformed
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

-- | The configured origin text, which printed URLs start with, and its host.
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
bearerUrl origin bearer = renderPublicOrigin origin <> "/b/" <> bearer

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

-- | A DNS name in lowercase ASCII whose last label is not numeric, so that it cannot be mistaken for an address.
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

-- | A port from 1 to 65535.
parsePort :: Text -> Maybe Int
parsePort text = do
    port <- parsePositive text
    guard (port <= 65535)
    pure (fromIntegral port)

------------------------------------------------------------------------
-- Numbers
------------------------------------------------------------------------

-- | A positive number of any size, written without a sign or leading zeros.
parsePositive :: Text -> Maybe Natural
parsePositive text = do
    guard (Text.all isDigit text && not (Text.isPrefixOf "0" text))
    readMaybe (Text.unpack text)

------------------------------------------------------------------------
-- Errors
------------------------------------------------------------------------

data Variable = DataDirectoryVariable | ListenVariable | PublicOriginVariable | QuotaVariable
    deriving stock (Bounded, Enum, Eq, Show)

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

-- | What the names of all variables of Eselsohr start with.
variablePrefix :: String
variablePrefix = "ESELSOHR_"

knownNames :: [Text]
knownNames = map variableName [minBound .. maxBound]

-- | An operator message naming the variable and its expected form.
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
