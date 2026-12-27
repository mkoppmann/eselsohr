{- |
Module      : Eselsohr.WebUrl
Description : Validated HTTP and HTTPS bookmark URLs

A t'WebUrl' is an absolute HTTP or HTTPS URL with a nonempty host, no user information, and an omitted or default port.
'parseWebUrl' normalizes the scheme and host, removes explicit default ports, and encodes Unicode text and the other characters that browsers show in an address.
It accepts local and private hosts, so a fetch still needs the checks of "Eselsohr.Fetch.Address".
-}
module Eselsohr.WebUrl
    ( WebUrl
    , WebUrlError (..)
    , parseWebUrl
    , resolveReference
    , renderWebUrl
    , urlHost
    , hostName
    , urlTarget
    , isHttps
    ) where

import Control.Monad (unless, when)
import Data.Bifunctor (first)
import Data.Char (isAscii, isControl, isSpace, toLower)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Network.URI (URI (..), URIAuth (..))
import Network.URI qualified as URI
import Text.IDNA2008 qualified as IDNA

-- | The parts of a t'URI', but without lists of characters, which would take much more memory.
data WebUrl = WebUrl
    { scheme :: Text
    , host :: Text
    , path :: Text
    , query :: Text
    , fragment :: Text
    }
    deriving stock (Eq)

data WebUrlError
    = UrlTooLong
    | InvalidUrlSyntax
    | UnsupportedScheme
    | InvalidHost
    | UserInfoNotAllowed
    | NonstandardPort
    deriving stock (Eq, Show)

parseWebUrl :: Text -> Either WebUrlError WebUrl
parseWebUrl input = parseWith URI.parseURI input >>= normalize

-- | Resolve a reference, such as the target of a redirect, against the URL that answered with it.
resolveReference :: WebUrl -> Text -> Either WebUrlError WebUrl
resolveReference base input = do
    reference <- parseWith URI.parseURIReference input
    -- Resolving an absolute reference without a host could turn a part of its path into one.
    normalize (if null (uriScheme reference) then reference `URI.relativeTo` toUri base else reference)

parseWith :: (String -> Maybe URI) -> Text -> Either WebUrlError URI
parseWith parser input = do
    when (isTooLong input) (Left UrlTooLong)
    when (Text.any forbidden input) (Left InvalidUrlSyntax)
    let (start, target) = splitAfterHost input
    maybe (Left InvalidUrlSyntax) Right . parser $ escape isAscii start <> escape (\c -> isAscii c && c `notElem` shown) target
  where
    forbidden c = isControl c || isSpace c || c `elem` ['\\', '\x2028', '\x2029']
    escape kept = URI.escapeURIString kept . Text.unpack
    -- Browsers show them in an address, although the syntax of URLs only allows them as escapes.
    shown = "[]^`{|}" :: String

-- | Split a URL or a reference. If it has no host, the first part is empty.
splitAfterHost :: Text -> (Text, Text)
splitAfterHost input
    | not (Text.null slashes) && (Text.null start || isScheme start) = first ((start <> "//") <>) (Text.break endsHost (Text.drop 2 slashes))
    | otherwise = ("", input)
  where
    (start, slashes) = Text.breakOn "//" input
    isScheme = (== ":") . Text.dropWhile (\c -> c /= ':' && not (endsHost c))
    endsHost c = c `elem` ['/', '?', '#']

isTooLong :: Text -> Bool
isTooLong text = Text.compareLength text 8192 == GT

normalize :: URI -> Either WebUrlError WebUrl
normalize uri = do
    let lowered = map toLower (uriScheme uri)
    defaultPort <- case lowered of
        "http:" -> Right "80"
        "https:" -> Right "443"
        _ -> Left UnsupportedScheme

    authority <- maybe (Left InvalidHost) Right (uriAuthority uri)
    unless (null (uriUserInfo authority)) (Left UserInfoNotAllowed)
    let port = uriPort authority
    unless (null port || dropWhile (== '0') (drop 1 port) == defaultPort) (Left NonstandardPort)
    normalized <- normalizeHost (Text.pack (uriRegName authority))

    let url =
            WebUrl
                { scheme = Text.pack lowered
                , host = normalized
                , path = Text.pack (uriPath uri)
                , query = Text.pack (uriQuery uri)
                , fragment = Text.pack (uriFragment uri)
                }
    when (isTooLong (renderWebUrl url)) (Left UrlTooLong)
    Right url

toUri :: WebUrl -> URI
toUri url =
    URI
        { uriScheme = Text.unpack (scheme url)
        , uriAuthority = Just (URIAuth "" (Text.unpack (host url)) "")
        , uriPath = Text.unpack (path url)
        , uriQuery = Text.unpack (query url)
        , uriFragment = Text.unpack (fragment url)
        }

normalizeHost :: Text -> Either WebUrlError Text
normalizeHost name = case Text.stripPrefix "[" name >>= Text.stripSuffix "]" of
    Just address -> do
        unless (URI.isIPv6address (Text.unpack address)) (Left InvalidHost)
        Right (Text.toLower name)
    Nothing -> do
        let decoded = Text.pack (URI.unEscapeString (Text.unpack name))
        (domain, _) <- first (const InvalidHost) (IDNA.parseDomainOpts IDNA.idnLabelForms flags decoded)
        when (null (IDNA.toLabels domain)) (Left InvalidHost)
        Right (IDNA.domainToAscii domain <> if "." `Text.isSuffixOf` decoded then "." else "")
  where
    flags = IDNA.defaultIdnaFlags <> IDNA.MAPCASE <> IDNA.MAPNFC

renderWebUrl :: WebUrl -> Text
renderWebUrl url = scheme url <> "//" <> host url <> path url <> query url <> fragment url

-- | The host without user information or a port; an IPv6 address keeps its brackets.
urlHost :: WebUrl -> Text
urlHost = host

-- | Like 'urlHost', but without the dot that can end a complete domain name.
hostName :: WebUrl -> Text
hostName url = fromMaybe (host url) (Text.stripSuffix "." (host url))

-- | The path and the query, as a request contains them.
urlTarget :: WebUrl -> Text
urlTarget url = (if Text.null (path url) then "/" else path url) <> query url

isHttps :: WebUrl -> Bool
isHttps = (== "https:") . scheme
