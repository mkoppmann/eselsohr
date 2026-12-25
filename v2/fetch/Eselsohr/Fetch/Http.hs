{- |
Module      : Eselsohr.Fetch.Http
Description : Requests for the page behind a URL

'withPage' requests a URL, follows its redirects, and passes the last response to a function while its connection is still open.
It starts one t'Eselsohr.Fetch.Visit.Visit' and always continues with the latest one, which ends the redirects, and requests each URL over a connection of its own from "Eselsohr.Fetch.Connect".
So the target of a redirect passes the same checks as the submitted URL.

A response redirects if its status is 301, 302, 303, 307, or 308 and it has a @Location@ header.
Every other response is the last one, also one that reports an error, and also an interim one other than 100 and 103, which @http-client@ doesn’t skip.

A request names the host, Eselsohr, and the accepted types, and contains nothing about the holder, the previous URL, or the cookies of an earlier response.
Proxies in the environment have no effect, because @http-client@ only reads them for connections that it opens itself.

A response has at most 100 headers of 16 KiB each, and its body begins within the first 64 KiB of the connection.
They include the TLS handshake and interim responses such as early hints, of which @http-client@ accepts any number.
The body has no limit here, and a function that reads it handles the errors of the connection itself.

A t'PageFailure' contains neither a URL nor an error message, because both could contain secrets.

> withPage connector own url (pure . responseHeaders)
-}
module Eselsohr.Fetch.Http
    ( withPage
    , PageFailure (..)
    ) where

import Control.Exception (tryJust)
import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text.Encoding (encodeUtf8)
import Eselsohr.Fetch.Connect (ConnectFailure, Connector, connectionError, withConnection)
import Eselsohr.Fetch.Visit (OwnHost, Visit, VisitRefusal, followRedirect, startVisit, visitUrl)
import Eselsohr.WebUrl (WebUrl, urlHost, urlTarget)
import Network.HTTP.Client (BodyReader, Response, decompress, defaultRequest, responseHeaders, responseStatus)
import Network.HTTP.Client.Internal (Connection (..), dummyManaged, getResponse)
import Network.HTTP.Types.Status (statusCode)

data PageFailure
    = -- | The submitted URL or the target of a redirect may not be requested.
      NotVisited VisitRefusal
    | -- | There is no connection to one of the websites.
      NotConnected ConnectFailure
    | -- | A website closed the connection, exceeded a limit, or didn’t answer with HTTP.
      InvalidResponse
    deriving stock (Eq, Show)

-- | What the connection to one website led to.
data Answer a
    = Failed
    | Redirected ByteString
    | Finished a

-- | The function gets the response to the last request, and its result must not contain the body, which ends with the connection.
withPage :: Connector -> OwnHost -> WebUrl -> (Response BodyReader -> IO a) -> IO (Either PageFailure a)
withPage connector own url use = visiting (startVisit own url)
  where
    visiting = either (pure . Left . NotVisited) request
    request visit = do
        connected <- withConnection connector 65536 visit (ask visit)
        case connected of
            Left failure -> pure (Left (NotConnected failure))
            Right Failed -> pure (Left InvalidResponse)
            Right (Redirected location) -> visiting (followRedirect visit location)
            Right (Finished result) -> pure (Right result)
    ask visit connection allow = do
        answered <- tryJust connectionError (exchange connection visit)
        case answered of
            Left () -> pure Failed
            Right response -> maybe (allow maxBound >> Finished <$> use response) (pure . Redirected) (redirectTarget response)

redirectTarget :: Response body -> Maybe ByteString
redirectTarget response = do
    guard (statusCode (responseStatus response) `elem` [301, 302, 303, 307, 308])
    lookup "Location" (responseHeaders response)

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
