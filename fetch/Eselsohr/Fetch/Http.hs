{- |
Module      : Eselsohr.Fetch.Http
Description : Requests for the page behind a URL and its title

'fetchPage' starts one t'Eselsohr.Fetch.Visit.Visit' and always continues with the latest one, so the redirects end.
Each URL is requested over a connection of its own, so the target of a redirect passes the same checks as the submitted URL.

The last response contains a page if its status is 200 and its type HTML or XHTML, whatever its body looks like.
Nothing that a page refers to is requested.
A request contains nothing about the holder, the previous URL, or the cookies of an earlier response.
Proxies in the environment have no effect, because @http-client@ only reads them for connections that it opens itself.

The limits of time and memory arrive as asynchronous exceptions, so the caller must not mask them.

A t'PageFailure' contains neither a URL nor an error message, because both could contain secrets.

> fetchTitle (publicWeb io connector) url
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
import Data.IORef (IORef, newIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Text.Encoding (encodeUtf8)
import Eselsohr.Fetch (PublicWeb (..))
import Eselsohr.Fetch.Connect (ConnectFailure, Connector, connectionError, ownHost, withConnection, withFreePlace)
import Eselsohr.Fetch.Title (pageTitle)
import Eselsohr.Fetch.Visit (Visit, VisitRefusal, followRedirect, startVisit, visitUrl)
import Eselsohr.WebUrl (WebUrl, urlHost, urlTarget)
import Network.HTTP.Client (BodyReader, Response, brRead, decompress, defaultRequest, responseBody, responseHeaders, responseStatus)
import Network.HTTP.Client.Internal (Connection (..), dummyManaged, getResponse)
import Network.HTTP.Types.Status (statusCode)
import System.Mem (disableAllocationLimit, enableAllocationLimit, setAllocationCounter)
import System.Timeout (timeout)

-- | Whoever makes this capability chooses the network and the host of Eselsohr with the t'Connector'.
publicWeb :: IOE e -> Connector -> PublicWeb e
publicWeb io connector = PublicWeb $ \url -> effIO io $ do
    fetched <- fetchPage connector url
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

data Answer
    = Redirected ByteString
    | Finished (Either PageFailure ByteString)

fetchPage :: Connector -> WebUrl -> IO (Either PageFailure ByteString)
fetchPage connector url = withinPlaces connector . withinMemory . withinTime $ visiting (startVisit (ownHost connector) url)
  where
    visiting = either (pure . Left . NotVisited) request
    request visit = do
        -- The body has to begin within the first 64 KiB, because @http-client@ accepts any number of interim responses.
        left <- newIORef 65536
        connected <- withConnection connector left visit (ask visit left)
        case connected of
            Left failure -> pure (Left (NotConnected failure))
            Right (Redirected location) -> visiting (followRedirect visit location)
            Right (Finished result) -> pure result

ask :: Visit -> IORef Int -> Connection -> IO Answer
ask visit left connection = do
    answered <- tryJust connectionError (exchange connection visit)
    case answered of
        Left () -> pure (Finished (Left InvalidResponse))
        Right response
            | Just location <- redirectTarget response -> pure (Redirected location)
            | isPage response -> writeIORef left 1048576 >> Finished . Right <$> readBody (responseBody response)
            | otherwise -> pure (Finished (Left NoPage))

redirectTarget :: Response body -> Maybe ByteString
redirectTarget response = do
    guard (statusCode (responseStatus response) `elem` [301, 302, 303, 307, 308])
    lookup "Location" (responseHeaders response)

isPage :: Response body -> Bool
isPage response = statusCode (responseStatus response) == 200 && maybe False isHtml (lookup "Content-Type" (responseHeaders response))
  where
    isHtml = (`elem` ["text/html", "application/xhtml+xml"]) . Char8.map toLower . Char8.strip . Char8.takeWhile (/= ';')

-- | A connection fails at its limit, but the title is near the start of a page, so what arrived of a longer or interrupted one is returned, except for a last chunk without its end.
readBody :: BodyReader -> IO ByteString
readBody body = ByteString.concat <$> chunks
  where
    chunks = do
        received <- tryJust connectionError (brRead body)
        case received of
            Right chunk | not (ByteString.null chunk) -> (chunk :) <$> chunks
            _ -> pure []

exchange :: Connection -> Visit -> IO (Response BodyReader)
exchange connection visit = do
    connectionWrite connection (requestText (visitUrl visit))
    -- 101 allows 100 headers, of 16 KiB each, because the library counts the blank line at the end as another one.
    getResponse (Just 16384) (Just 101) Nothing plain (dummyManaged connection) Nothing
  where
    -- The library reads from it how to treat the body, but nothing about the destination.
    plain = defaultRequest{decompress = const False}

-- | All that a website learns from a request, apart from the address of the server.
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

------------------------------------------------------------------------
-- Limits of a fetch
------------------------------------------------------------------------

-- | At most eight fetches run at once over the same t'Connector', and a further one fails at once, so parallel fetches can’t multiply the other limits any further.
withinPlaces :: Connector -> IO (Either PageFailure a) -> IO (Either PageFailure a)
withinPlaces connector = fmap (fromMaybe (Left TooManyFetches)) . withFreePlace connector

{- | A fetch may allocate 32 MiB, because the libraries can need many times the size of what they receive, for example for a page in tiny chunks or a certificate with thousands of names.
The runtime counts all that this thread has allocated, including memory that is free again, and nothing of other threads.
-}
withinMemory :: IO (Either PageFailure a) -> IO (Either PageFailure a)
withinMemory = handle (\AllocationLimitExceeded -> pure (Left TooLarge)) . bracket_ (setAllocationCounter 33554432 >> enableAllocationLimit) disableAllocationLimit

-- | A fetch has five seconds, including every lookup and redirect.
withinTime :: IO (Either PageFailure a) -> IO (Either PageFailure a)
withinTime = fmap (fromMaybe (Left TooSlow)) . timeout 5000000
