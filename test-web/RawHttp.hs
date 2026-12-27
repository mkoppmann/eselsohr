{- |
Module      : RawHttp
Description : Raw HTTP exchanges with a local test listener

'exchange' connects to a port on 127.0.0.1, sends the given bytes unchanged, so that tests can send malformed requests, closes its sending side, and reads the reply for at most five seconds.
Reading ends at the declared length, because a server that closes the connection before it has read the whole request can reset it.
Requests don’t ask to close the connection, like those of a reverse proxy.

'exchangeMaybe' returns 'Nothing' when the server closes without answering, and 'exchangeBytes' returns the raw reply, which is empty then.
'exchangeAll' sends bytes that may hold several requests, reads until the server closes the connection, and returns the status codes of all replies.
'exchangeThrough' is 'exchange' for the path of a Unix socket.
-}
module RawHttp
    ( Exchange (..)
    , exchange
    , exchangeMaybe
    , exchangeBytes
    , exchangeAll
    , exchangeThrough
    , exchangeLate
    , withConnection
    , loopback
    , request
    , requestAt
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

-- | What a server answered, whether the request went through a socket or not.
data Exchange = Exchange
    { exchangeStatus :: Int
    , exchangeHeaders :: [(CI ByteString, ByteString)]
    , exchangeBody :: ByteString
    }
    deriving stock (Eq, Show)

request :: ByteString -> ByteString -> [ByteString] -> ByteString -> ByteString
request = requestAt "localhost"

requestAt :: ByteString -> ByteString -> ByteString -> [ByteString] -> ByteString -> ByteString
requestAt host method path headers body =
    ByteString.concat
        [ method <> " " <> path <> " HTTP/1.1\r\n"
        , "Host: " <> host <> "\r\n"
        , ByteString.concat (map (<> "\r\n") headers)
        , "\r\n"
        , body
        ]

exchange :: PortNumber -> ByteString -> IO Exchange
exchange port bytes = exchangeBytes port bytes >>= either fail pure . parseResponse

exchangeThrough :: FilePath -> ByteString -> IO Exchange
exchangeThrough path bytes = exchangeUntil complete AF_UNIX (SockAddrUnix path) bytes >>= either fail pure . parseResponse

exchangeMaybe :: PortNumber -> ByteString -> IO (Maybe Exchange)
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

{- | Post a body of this size to a path, where the action returns the body once the application waits for it, which Warp reports with the status 100.
The sending side stays open, and the reply ends when the server closes the connection, which can take six seconds after a stop.
-}
exchangeLate :: PortNumber -> ByteString -> Int -> IO ByteString -> IO (Maybe Exchange)
exchangeLate port path size body = do
    reply <- timeout 10000000 . withConnection AF_INET (loopback port) $ \socket' -> do
        sendAll socket' (request "POST" path ["Content-Length: " <> Char8.pack (show size), "Expect: 100-continue"] "")
        interim <- receiveUntil ("\r\n\r\n" `ByteString.isSuffixOf`) socket'
        if "HTTP/1.1 100 " `ByteString.isPrefixOf` interim then body >>= sendAll socket' else fail ("no status 100: " <> show interim)
        receiveUntil (const False) socket'
    maybe (fail "the server did not close the connection within ten seconds") parseReply reply

-- | Read until the predicate holds for what was received or the server closes the connection.
exchangeUntil :: (ByteString -> Bool) -> Family -> SockAddr -> ByteString -> IO ByteString
exchangeUntil enough family address bytes = do
    reply <- timeout 5000000 . withConnection family address $ \socket' -> do
        sendAll socket' bytes
        shutdown socket' ShutdownSend
        receiveUntil enough socket'
    maybe (fail "no complete reply within five seconds") pure reply

withConnection :: Family -> SockAddr -> (Socket -> IO a) -> IO a
withConnection family address use = bracket (socket family Stream defaultProtocol) close $ \socket' -> connect socket' address >> use socket'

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

complete :: ByteString -> Bool
complete received = case parseResponse received of
    Right response
        | "\r\n\r\n" `ByteString.isInfixOf` received
        , [value] <- header "Content-Length" response
        , Just (size, "") <- Char8.readInt value ->
            ByteString.length (exchangeBody response) >= size
    _ -> False

parseReply :: ByteString -> IO (Maybe Exchange)
parseReply reply = if ByteString.null reply then pure Nothing else Just <$> either fail pure (parseResponse reply)

parseResponse :: ByteString -> Either String Exchange
parseResponse reply = do
    let (head', rest) = ByteString.breakSubstring "\r\n\r\n" reply
    (statusLine, headerLines) <- case Char8.lines (Char8.filter (/= '\r') head') of
        line : others -> Right (line, others)
        [] -> Left "empty reply"
    status <- case Char8.words statusLine of
        _ : code : _ | Just (value, "") <- Char8.readInt code -> Right value
        _ -> Left ("malformed status line: " <> show statusLine)
    pure (Exchange status (map field headerLines) (ByteString.drop 4 rest))
  where
    field line =
        let (name, value) = Char8.break (== ':') line
         in (CI.mk name, Char8.dropWhile (== ' ') (ByteString.drop 1 value))

header :: CI ByteString -> Exchange -> [ByteString]
header name = map snd . filter ((== name) . fst) . exchangeHeaders
