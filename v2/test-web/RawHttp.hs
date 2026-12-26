{- |
Module      : RawHttp
Description : Raw HTTP exchanges with a local test listener

'exchange' connects to a port on 127.0.0.1, sends the given bytes unchanged, closes its sending side, and reads the reply until its @Content-Length@ is complete, the server closes the connection, or five seconds pass.
Because the bytes are sent unchanged, tests can send malformed request lines that no HTTP client library would produce.
Reading ends at the declared length, because a server that closes the connection before it has read the whole request can reset it.
Requests don’t ask to close the connection, like those of a reverse proxy.

The reply is split into its status code, its headers with case-insensitive names, and the bytes after the header block.
'exchangeMaybe' returns 'Nothing' when the server closes without answering, and 'exchangeBytes' returns the raw reply, which is empty then.
'exchangeAll' sends bytes that may hold several requests, reads until the server closes the connection, and returns the status codes of all replies.
'exchangeThrough' is 'exchange' for the path of a Unix socket.
'exchangeLate' runs an action in the middle of a request, keeps its sending side open, and returns 'Nothing' like 'exchangeMaybe'.
'withConnection' only connects.
-}
module RawHttp
    ( RawResponse (..)
    , exchange
    , exchangeMaybe
    , exchangeBytes
    , exchangeAll
    , exchangeThrough
    , exchangeLate
    , withConnection
    , loopback
    , request
    , requestTo
    , header
    ) where

import Control.Exception (bracket)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.CaseInsensitive (CI)
import Data.CaseInsensitive qualified as CI
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import System.Timeout (timeout)

data RawResponse = RawResponse
    { rawStatus :: Int
    , rawHeaders :: [(CI ByteString, ByteString)]
    , rawBody :: ByteString
    }
    deriving stock (Eq, Show)

-- | A well-formed request with a method, path, extra header lines, and body.
request :: ByteString -> ByteString -> [ByteString] -> ByteString -> ByteString
request = requestTo "localhost"

-- | A request whose @Host@ header names the given host.
requestTo :: ByteString -> ByteString -> ByteString -> [ByteString] -> ByteString -> ByteString
requestTo host method path headers body =
    ByteString.concat
        [ method <> " " <> path <> " HTTP/1.1\r\n"
        , "Host: " <> host <> "\r\n"
        , ByteString.concat (map (<> "\r\n") headers)
        , "\r\n"
        , body
        ]

exchange :: PortNumber -> ByteString -> IO RawResponse
exchange port bytes = exchangeBytes port bytes >>= either fail pure . parseResponse

exchangeThrough :: FilePath -> ByteString -> IO RawResponse
exchangeThrough path bytes = exchangeUntil complete AF_UNIX (SockAddrUnix path) bytes >>= either fail pure . parseResponse

exchangeMaybe :: PortNumber -> ByteString -> IO (Maybe RawResponse)
exchangeMaybe port bytes = exchangeBytes port bytes >>= parseReply

exchangeBytes :: PortNumber -> ByteString -> IO ByteString
exchangeBytes = exchangeUntil complete AF_INET . loopback

exchangeAll :: PortNumber -> ByteString -> IO [Int]
exchangeAll port bytes = statuses <$> exchangeUntil (const False) AF_INET (loopback port) bytes
  where
    -- Warp answers with HTTP/1.0 when it rejects a request itself.
    statuses replies = case ByteString.breakSubstring "HTTP/1." replies of
        (_, "") -> []
        (_, reply) -> maybe [] (\(code, rest) -> code : statuses rest) (Char8.readInt (ByteString.drop 9 reply))

{- | Post a body of this size to a path, where the action returns the body once the application waits for it.
Warp reports this with the status 100, for which the request asks.
The reply ends when the server closes the connection, which can take six seconds after a stop.
-}
exchangeLate :: PortNumber -> ByteString -> Int -> IO ByteString -> IO (Maybe RawResponse)
exchangeLate port path size body = do
    reply <- timeout 10000000 . withConnection AF_INET (loopback port) $ \socket' -> do
        sendAll socket' (request "POST" path ["Content-Length: " <> Char8.pack (show size), "Expect: 100-continue"] "")
        interim <- receiveUntil ("\r\n\r\n" `ByteString.isSuffixOf`) socket'
        if "HTTP/1.1 100 " `ByteString.isPrefixOf` interim then body >>= sendAll socket' else fail ("no status 100: " <> show interim)
        receiveUntil (const False) socket'
    maybe (fail "the server did not close the connection within ten seconds") parseReply reply

-- | Send the bytes and read until the predicate holds for what was received or the server closes the connection.
exchangeUntil :: (ByteString -> Bool) -> Family -> SockAddr -> ByteString -> IO ByteString
exchangeUntil enough family address bytes = do
    reply <- timeout 5000000 . withConnection family address $ \socket' -> do
        sendAll socket' bytes
        shutdown socket' ShutdownSend
        receiveUntil enough socket'
    maybe (fail "no complete reply within five seconds") pure reply

withConnection :: Family -> SockAddr -> (Socket -> IO a) -> IO a
withConnection family address = bracket open close
  where
    open = do
        socket' <- socket family Stream defaultProtocol
        connect socket' address
        pure socket'

receiveUntil :: (ByteString -> Bool) -> Socket -> IO ByteString
receiveUntil enough socket' = receive ""
  where
    receive received
        | enough received = pure received
        | otherwise = do
            chunk <- recv socket' 65536
            if ByteString.null chunk then pure received else receive (received <> chunk)

loopback :: PortNumber -> SockAddr
loopback port = SockAddrInet port (tupleToHostAddress (127, 0, 0, 1))

-- | Whether a reply holds its header block and as many body bytes as its @Content-Length@ declares.
complete :: ByteString -> Bool
complete received = case parseResponse received of
    Right response
        | "\r\n\r\n" `ByteString.isInfixOf` received
        , [value] <- header "Content-Length" response
        , Just (size, "") <- Char8.readInt value ->
            ByteString.length (rawBody response) >= size
    _ -> False

-- | Parse a reply, unless the server closed the connection without one.
parseReply :: ByteString -> IO (Maybe RawResponse)
parseReply reply = if ByteString.null reply then pure Nothing else Just <$> either fail pure (parseResponse reply)

parseResponse :: ByteString -> Either String RawResponse
parseResponse reply = do
    let (head', rest) = ByteString.breakSubstring "\r\n\r\n" reply
    (statusLine, headerLines) <- case Char8.lines (Char8.filter (/= '\r') head') of
        line : others -> Right (line, others)
        [] -> Left "empty reply"
    status <- case Char8.words statusLine of
        _ : code : _ | Just (value, "") <- Char8.readInt code -> Right value
        _ -> Left ("malformed status line: " <> show statusLine)
    pure (RawResponse status (map field headerLines) (ByteString.drop 4 rest))
  where
    field line =
        let (name, value) = Char8.break (== ':') line
         in (CI.mk name, Char8.dropWhile (== ' ') (ByteString.drop 1 value))

-- | Every value of a header in a response.
header :: CI ByteString -> RawResponse -> [ByteString]
header name = map snd . filter ((== name) . fst) . rawHeaders
