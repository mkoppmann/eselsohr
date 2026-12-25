{- |
Module      : Eselsohr.Fetch.Http
Description : Requests for the page behind a URL and its title

'fetchPage' requests a URL, follows its redirects, and returns the HTML of the page behind them.
It starts one t'Eselsohr.Fetch.Visit.Visit' and always continues with the latest one, which ends the redirects, and requests each URL over a connection of its own from "Eselsohr.Fetch.Connect".
So the target of a redirect passes the same checks as the submitted URL.

A response redirects if its status is 301, 302, 303, 307, or 308 and it has a @Location@ header.
Every other response is the last one, also an interim one other than 100 and 103, which @http-client@ doesn’t skip.
It contains a page if its status is 200 and its type HTML or XHTML, whatever its body looks like.
Nothing that a page refers to is requested.

A request names the host, Eselsohr, and the accepted types, and contains nothing about the holder, the previous URL, or the cookies of an earlier response.
It asks for a body without compression, and one that is compressed regardless stays as it is.
Proxies in the environment have no effect, because @http-client@ only reads them for connections that it opens itself.

A fetch ends after five seconds, including every lookup and redirect.
A response has at most 100 headers of 16 KiB each, and its body begins within the first 64 KiB of the connection.
They include the TLS handshake and interim responses such as early hints, of which @http-client@ accepts any number.
The body then gets one MiB, again counted at the socket.
What arrived of a longer or interrupted body is still returned, because the title of a page is near its start, except for a last chunk without its end.

A fetch also ends when it has allocated 32 MiB, because the libraries can need many times the size of what they receive, for example for a page in tiny chunks or a certificate with thousands of names.
Both of these limits arrive as asynchronous exceptions, so the caller must not mask them.

At most eight fetches run at once over the same t'Connector', and a further one fails at once, so parallel fetches can’t multiply the limits any further.

A t'PageFailure' contains neither a URL nor an error message, because both could contain secrets.

'publicWeb' is the handler of the capability in "Eselsohr.Fetch", which only returns the title of the page.
Whoever makes it chooses the network of the t'Connector' and the host that belongs to Eselsohr.

> fetchTitle (publicWeb io connector own) url
-}
module Eselsohr.Fetch.Http
    ( publicWeb

      -- * Pages
    , fetchPage
    , PageFailure (..)
    ) where

import Bluefin.IO (IOE, effIO)
import Control.Exception (AllocationLimitExceeded (..), bracket_, evaluate, handle, tryJust)
import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Char (toLower)
import Data.Maybe (fromMaybe)
import Data.Text.Encoding (encodeUtf8)
import Eselsohr.Fetch (PublicWeb (..))
import Eselsohr.Fetch.Connect (ConnectFailure, Connector, connectionError, withConnection, withFreePlace)
import Eselsohr.Fetch.Title (pageTitle)
import Eselsohr.Fetch.Visit (OwnHost, Visit, VisitRefusal, followRedirect, startVisit, visitUrl)
import Eselsohr.WebUrl (WebUrl, urlHost, urlTarget)
import Network.HTTP.Client (BodyReader, Response, brRead, decompress, defaultRequest, responseBody, responseHeaders, responseStatus)
import Network.HTTP.Client.Internal (Connection (..), dummyManaged, getResponse)
import Network.HTTP.Types.Status (statusCode)
import System.Mem (disableAllocationLimit, enableAllocationLimit, setAllocationCounter)
import System.Timeout (timeout)

-- | The capability to fetch titles through a connector.
publicWeb :: IOE e -> Connector -> OwnHost -> PublicWeb e
publicWeb io connector own = PublicWeb $ \url -> effIO io $ do
    fetched <- fetchPage connector own url
    -- Otherwise the result would keep the whole page in memory until someone looks at it.
    evaluate (either (const Nothing) pageTitle fetched)

------------------------------------------------------------------------
-- Pages
------------------------------------------------------------------------

data PageFailure
    = -- | Eight other fetches are running.
      TooManyFetches
    | -- | The submitted URL or the target of a redirect may not be requested.
      NotVisited VisitRefusal
    | -- | There is no connection to one of the websites.
      NotConnected ConnectFailure
    | -- | A website closed the connection, exceeded a limit before the body, or didn’t answer with HTTP.
      InvalidResponse
    | -- | The last response reports an error or contains something else than HTML.
      NoPage
    | -- | The fetch took longer than five seconds.
      TooSlow
    | -- | The fetch allocated more than 32 MiB.
      TooLarge
    deriving stock (Eq, Show)

-- | What the connection to one website led to.
data Answer
    = Redirected ByteString
    | Finished (Either PageFailure ByteString)

fetchPage :: Connector -> OwnHost -> WebUrl -> IO (Either PageFailure ByteString)
fetchPage connector own url = fmap (fromMaybe (Left TooManyFetches)) . withFreePlace connector . withinMemory . fmap (fromMaybe (Left TooSlow)) . timeout 5000000 $ visiting (startVisit own url)
  where
    visiting = either (pure . Left . NotVisited) request
    request visit = do
        connected <- withConnection connector 65536 visit (ask visit)
        case connected of
            Left failure -> pure (Left (NotConnected failure))
            Right (Redirected location) -> visiting (followRedirect visit location)
            Right (Finished result) -> pure result

-- | Limit what a fetch allocates, including memory that is free again, because the runtime only counts this sum.
withinMemory :: IO (Either PageFailure a) -> IO (Either PageFailure a)
withinMemory = handle (\AllocationLimitExceeded -> pure (Left TooLarge)) . bracket_ (setAllocationCounter 33554432 >> enableAllocationLimit) disableAllocationLimit

-- | Request the URL of a visit over a connection, and set the limit of the connection for the body once the headers are read.
ask :: Visit -> Connection -> (Int -> IO ()) -> IO Answer
ask visit connection allow = do
    answered <- tryJust connectionError (exchange connection visit)
    case answered of
        Left () -> pure (Finished (Left InvalidResponse))
        Right response
            | Just location <- redirectTarget response -> pure (Redirected location)
            | isPage response -> allow 1048576 >> Finished . Right <$> readBody (responseBody response)
            | otherwise -> pure (Finished (Left NoPage))

redirectTarget :: Response body -> Maybe ByteString
redirectTarget response = do
    guard (statusCode (responseStatus response) `elem` [301, 302, 303, 307, 308])
    lookup "Location" (responseHeaders response)

isPage :: Response body -> Bool
isPage response = statusCode (responseStatus response) == 200 && maybe False isHtml (lookup "Content-Type" (responseHeaders response))
  where
    isHtml = (`elem` ["text/html", "application/xhtml+xml"]) . Char8.map toLower . Char8.strip . Char8.takeWhile (/= ';')

-- | Read a body until it ends or its connection fails, for example at the limit.
readBody :: BodyReader -> IO ByteString
readBody body = ByteString.concat <$> chunks
  where
    chunks = do
        received <- tryJust connectionError (brRead body)
        case received of
            Right chunk | not (ByteString.null chunk) -> (chunk :) <$> chunks
            _ -> pure []

-- | Send the request of a visit and read the response up to its body.
exchange :: Connection -> Visit -> IO (Response BodyReader)
exchange connection visit = do
    connectionWrite connection (requestText (visitUrl visit))
    -- The library counts the blank line at the end as a header.
    getResponse (Just 16384) (Just 101) Nothing plain (dummyManaged connection) Nothing
  where
    -- The library reads from it how to treat the body, but nothing about the destination.
    plain = defaultRequest{decompress = const False}

-- | Everything that a website learns from a request, apart from the address of the server.
requestText :: WebUrl -> ByteString
requestText url =
    ByteString.intercalate
        "\r\n"
        [ "GET " <> encodeUtf8 (urlTarget url) <> " HTTP/1.1"
        , "Host: " <> encodeUtf8 (urlHost url)
        , "User-Agent: Eselsohr"
        , "Accept: text/html, application/xhtml+xml"
        , "Accept-Encoding: identity"
        , "Connection: close"
        , ""
        , ""
        ]
