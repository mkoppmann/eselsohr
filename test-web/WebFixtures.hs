{- |
Module      : WebFixtures
Description : Collections, times, and requests in process

'runApplication' calls the whole application in the process of the test, including its middleware.
-}
module WebFixtures
    ( withCollections

      -- * Times
    , day
    , later
    , clockWithSamples

      -- * Articles
    , numberedArticle
    , anchorOf

      -- * Requests
    , Exchange (..)
    , application
    , applicationFinding
    , applicationWith
    , runApplication
    , formRequest
    , uploadType
    , uploadOf
    , bookmarkFile

      -- * Messages
    , ignoreMessages
    , capturingMessages
    , capturingStandardError

      -- * Assertions
    , assertSameResponse
    , assertContains
    , assertMissing
    ) where

import Assertions (requireRight, valid)
import Bluefin.IO (IOE, effIO)
import Control.Exception (bracket)
import Crypto.Random.Entropy (getEntropy)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), addDays, fromGregorian, getCurrentTime)
import Eselsohr.Article (Article (..), Title, mkTitle, newArticle)
import Eselsohr.Config (PublicOrigin, parsePublicOrigin)
import Eselsohr.Fetch (PublicWeb (..))
import Eselsohr.Id (ArticleId, parseArticleId, renderArticleId)
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.Runtime.Turns (newTurns)
import Eselsohr.Store.SQLite.Open (mkCollectionDirectory)
import Eselsohr.Web.Server qualified as Server
import Eselsohr.Web.Transfers (Transfers, newTransfers)
import Eselsohr.WebUrl (WebUrl, parseWebUrl)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import GHC.Stack (HasCallStack)
import Network.HTTP.Types (statusCode)
import Network.Wai (Application, Request, RequestBodyLength (..), defaultRequest, requestBodyLength, requestHeaders, requestMethod, responseHeaders, responseStatus, responseToStream, setRequestBodyChunks)
import Network.Wai.Internal (ResponseReceived (..))
import Paths (osPath)
import RawHttp (Exchange (..))
import System.IO (BufferMode (..), SeekMode (..), hClose, hSeek, hSetBuffering, stderr)
import System.IO.Temp (withSystemTempDirectory, withSystemTempFile)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, (@?=))

withCollections :: (FilePath -> CollectionHost -> IO a) -> IO a
withCollections use = withSystemTempDirectory "eselsohr-web" $ \path -> do
    directory <- mkCollectionDirectory (osPath path) >>= requireRight
    turns <- newTurns 100 5000000
    use path (CollectionHost directory (pure True) getCurrentTime getEntropy 5000 turns)

------------------------------------------------------------------------
-- Times
------------------------------------------------------------------------

-- | Midnight this many days after the start of 2026.
day :: Integer -> UTCTime
day n = UTCTime (addDays n (fromGregorian 2026 1 1)) 0

-- | A deadline that no clock of the tests reaches.
later :: UTCTime
later = UTCTime (fromGregorian 2100 1 1) 0

-- | A clock that shows the first time for this many samples, of which each transaction takes one, and then the second.
clockWithSamples :: Int -> UTCTime -> UTCTime -> IO (IO UTCTime)
clockWithSamples count before after = do
    samples <- newIORef 0
    pure $ atomicModifyIORef' samples (\n -> (n + 1, if n < count then before else after))

------------------------------------------------------------------------
-- Articles
------------------------------------------------------------------------

-- | An unread article with this number in its identifier, title, and URL, added on this day.
numberedArticle :: Int -> Article
numberedArticle number = newArticle (valid (parseArticleId identifier)) (valid (mkTitle ("Article " <> shown))) (valid (parseWebUrl ("https://example.com/" <> shown))) (day (fromIntegral number))
  where
    identifier = "123e4567-e89b-42d3-a456-" <> Text.justifyRight 12 '0' shown
    shown = Text.show number

anchorOf :: ArticleId -> Text
anchorOf = Text.takeWhileEnd (/= '-') . renderArticleId

------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------

-- | The application of a server that can’t find titles.
application :: (Text -> IO ()) -> CollectionHost -> Application
application = applicationFinding Nothing

-- | The application of a server that finds titles with this function, if there is one.
applicationFinding :: Maybe (WebUrl -> IO (Maybe Title)) -> (Text -> IO ()) -> CollectionHost -> Application
applicationFinding finding logMessage host received answer = do
    transfers <- newTransfers 5000000 60000000
    applicationWith transfers finding logMessage host received answer

-- | The same with places for imports and exports that other requests can use too.
applicationWith :: Transfers -> Maybe (WebUrl -> IO (Maybe Title)) -> (Text -> IO ()) -> CollectionHost -> Application
applicationWith transfers finding logMessage = Server.application testOrigin logMessage web transfers
  where
    web :: Maybe (IOE e -> PublicWeb e)
    web = (\titleOf io -> PublicWeb (effIO io . titleOf)) <$> finding

testOrigin :: PublicOrigin
testOrigin = valid (parsePublicOrigin "https://eselsohr.example")

runApplication :: (HasCallStack) => Application -> Request -> IO Exchange
runApplication app request = do
    result <- newIORef Nothing
    _ <- app request $ \response -> do
        body <- collectBody response
        writeIORef result (Just (Exchange (statusCode (responseStatus response)) (responseHeaders response) body))
        pure ResponseReceived
    readIORef result >>= maybe (assertFailure "the application did not respond") pure
  where
    collectBody response = do
        let (_, _, withBody) = responseToStream response
        chunks <- newIORef mempty
        withBody $ \stream -> stream (\chunk -> modifyIORef' chunks (<> chunk)) (pure ())
        LazyByteString.toStrict . toLazyByteString <$> readIORef chunks

-- | A request with this body, whose path is still missing.
formRequest :: ByteString -> IO Request
formRequest body = do
    remaining <- newIORef [body]
    let next = atomicModifyIORef' remaining $ \case
            chunk : rest -> (rest, chunk)
            [] -> ([], "")
    pure . setRequestBodyChunks next $
        defaultRequest
            { requestMethod = "POST"
            , requestHeaders = [("Content-Type", "application/x-www-form-urlencoded")]
            , requestBodyLength = KnownLength (fromIntegral (ByteString.length body))
            }

-- | The type and the content of a body with this file, as a browser sends them.
uploadType :: ByteString
uploadType = "multipart/form-data; boundary=----WebKitFormBoundaryabcdefghijklmnop"

uploadOf :: ByteString -> ByteString
uploadOf file = boundary <> "\r\nContent-Disposition: form-data; name=\"file\"; filename=\"bookmarks.html\"\r\nContent-Type: text/html\r\n\r\n" <> file <> "\r\n" <> boundary <> "--\r\n"
  where
    boundary = "------WebKitFormBoundaryabcdefghijklmnop"

-- | A file with these bookmarks, which begins with the name of the format.
bookmarkFile :: ByteString -> ByteString
bookmarkFile = ("<!DOCTYPE NETSCAPE-Bookmark-file-1>" <>)

------------------------------------------------------------------------
-- Messages
------------------------------------------------------------------------

ignoreMessages :: Text -> IO ()
ignoreMessages _ = pure ()

capturingMessages :: IO (Text -> IO (), IO [Text])
capturingMessages = do
    messages <- newIORef []
    pure (\message -> atomicModifyIORef' messages (\logged -> (logged <> [message], ())), readIORef messages)

-- | This redirects the whole process, so it relies on "Main" running one test at a time.
capturingStandardError :: IO a -> IO (a, ByteString)
capturingStandardError action = withSystemTempFile "eselsohr-stderr" $ \_ file -> do
    result <- bracket (hDuplicate stderr <* redirect file) (\original -> redirect original >> hClose original) (const action)
    hSeek file AbsoluteSeek 0
    (result,) <$> ByteString.hGetContents file
  where
    -- Production writes to standard error without a buffer, which a redirected handle would have.
    redirect target = hDuplicateTo target stderr >> hSetBuffering stderr NoBuffering

------------------------------------------------------------------------
-- Assertions
------------------------------------------------------------------------

-- | A failure shows the bodies only from shortly before their first difference.
assertSameResponse :: (HasCallStack) => Exchange -> Exchange -> Assertion
assertSameResponse expected response = shown response @?= shown expected
  where
    shown answer = (exchangeStatus answer, exchangeHeaders answer, ByteString.take 200 (ByteString.drop (same - 40) (exchangeBody answer)))
    same = length (takeWhile id (ByteString.zipWith (==) (exchangeBody expected) (exchangeBody response)))

assertContains :: (HasCallStack) => ByteString -> ByteString -> Assertion
assertContains html needle = assertBool ("missing " <> Char8.unpack needle) (needle `ByteString.isInfixOf` html)

assertMissing :: (HasCallStack) => ByteString -> ByteString -> Assertion
assertMissing html needle = assertBool ("unexpected " <> Char8.unpack needle) . not $ needle `ByteString.isInfixOf` html
