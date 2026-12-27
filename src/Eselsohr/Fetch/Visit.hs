{- |
Module      : Eselsohr.Fetch.Visit
Description : Which URLs a fetch requests

A fetch requests the submitted URL and then the target of each redirect, up to five of them.
Each request needs a t'Visit', so no URL is requested without the checks of this module.
The redirects only end if a fetch starts one visit and always continues with the latest one.

Every URL is a t'WebUrl', which excludes other schemes, user information, and other ports than the default one of the scheme.
A redirect may lead to another host and from HTTPS to HTTP.

No visit goes to the host of Eselsohr itself, because such a URL usually contains a bearer.
This compares names, in the form of 'hostName'; another name, address, or notation of the same host isn’t recognized.
"Eselsohr.Fetch.Address" decides about the addresses of the host, and needs those of the t'OwnHost' too, because it refuses them.

> startVisit own page >>= (`followRedirect` "/article")
-}
module Eselsohr.Fetch.Visit
    ( OwnHost
    , parseOwnHost
    , renderOwnHost
    , Visit
    , VisitRefusal (..)
    , startVisit
    , followRedirect
    , visitUrl
    ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8')
import Eselsohr.WebUrl (WebUrl, WebUrlError, hostName, parseWebUrl, resolveReference)

newtype OwnHost = OwnHost Text
    deriving stock (Eq, Show)

{- | Take the host of the public origin, without its scheme and its port.

A complete origin with one of them would match no URL, so it is an error here.
-}
parseOwnHost :: Text -> Either WebUrlError OwnHost
parseOwnHost host = OwnHost . hostName <$> parseWebUrl ("https://" <> host)

renderOwnHost :: OwnHost -> Text
renderOwnHost (OwnHost host) = host

data Visit = Visit
    { ownHost :: OwnHost
    , redirectsLeft :: Int
    , requested :: WebUrl
    }

data VisitRefusal
    = -- | The URL belongs to Eselsohr itself.
      LeadsToOwnHost
    | TooManyRedirects
    | -- | The target of a redirect isn’t a valid t'WebUrl'.
      InvalidRedirect
    deriving stock (Eq, Show)

startVisit :: OwnHost -> WebUrl -> Either VisitRefusal Visit
startVisit own = visit own 5

-- | Visit the target in the @Location@ header of the response to a visit.
followRedirect :: Visit -> ByteString -> Either VisitRefusal Visit
followRedirect previous location
    | redirectsLeft previous == 0 = Left TooManyRedirects
    | otherwise = do
        reference <- first (const InvalidRedirect) (decodeUtf8' location)
        target <- first (const InvalidRedirect) (resolveReference (requested previous) reference)
        visit (ownHost previous) (redirectsLeft previous - 1) target

visit :: OwnHost -> Int -> WebUrl -> Either VisitRefusal Visit
visit own redirects url
    | OwnHost (hostName url) == own = Left LeadsToOwnHost
    | otherwise = Right (Visit own redirects url)

-- | The field itself isn’t exported, because it could then be changed without the check.
visitUrl :: Visit -> WebUrl
visitUrl = requested
