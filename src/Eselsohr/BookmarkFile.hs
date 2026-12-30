{-# LANGUAGE RecordWildCards #-}

{- |
Module      : Eselsohr.BookmarkFile
Description : The file in which browsers and bookmark managers exchange bookmarks

The format is HTML without a specification, so 'renderBookmarkFile' only uses what these programs write themselves.
Chromium finds one bookmark in each line, and its time only if the names are in upper case.

The unread and the read articles are in two folders, because browsers store no read state.
The attribute @TOREAD@ repeats it for bookmark managers without folders, such as linkding.

Titles, URLs, and tags are escaped, so a text that somebody else chose stays one text, also if a browser shows the file as a page.

Every program writes the format in another way, but with its name at the beginning, so 'readBookmarkFile' refuses every file without this name, such as the page of a website.
Everything else can follow, and the function finds each @A@ element with @HREF@, wherever it stands, and ignores everything else, such as folders and descriptions.
An element without an end tag ends at the next bookmark, folder, description, or separator, or at the end of a list, and its title is lost.
A tag is broken if it has no end, if a quoted value contains a line break or is followed by anything but a space, or if another tag begins between its attributes, because then a quote or its end is missing.
The search goes on inside of a broken tag, so it can’t hide the next bookmark.
-}
module Eselsohr.BookmarkFile
    ( -- * Writing
      renderBookmarkFile

      -- * Reading
    , Bookmark (..)
    , Loss (..)
    , Unusable (..)
    , FileError (..)
    , readBookmarkFile
    , bookmarkedArticles
    ) where

import Control.Monad (guard, mfilter)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Char (isDigit, toLower, toUpper)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Data.Time (UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Eselsohr.Article (Article (..), ArticleState (..), Tags, Title, TitleError (..), firstTags, mkTitle, newArticle, noTags, renderTag, renderTitle, retag, setReadState, tagList, urlTitle)
import Eselsohr.Id (ArticleId)
import Eselsohr.Markup (TagPart (..), breakTag, endsName, resolveReferences, tagPart)
import Eselsohr.WebUrl (WebUrl, parseWebUrl, renderWebUrl)

------------------------------------------------------------------------
-- Writing
------------------------------------------------------------------------

renderBookmarkFile :: [Article] -> LazyByteString
renderBookmarkFile articles = Lazy.fromChunks . map (encodeUtf8 . (<> "\n")) $ header <> list (folder "Unread" Unread <> folder "Read" Read)
  where
    header =
        [ "<!DOCTYPE NETSCAPE-Bookmark-file-1>"
        , "<META HTTP-EQUIV=\"Content-Type\" CONTENT=\"text/html; charset=UTF-8\">"
        , "<TITLE>Bookmarks</TITLE>"
        , "<H1>Bookmarks</H1>"
        ]
    folder name state = case filter ((== state) . articleState) articles of
        [] -> []
        listed -> ("<DT><H3>" <> name <> "</H3>") : list (map bookmark listed)
    list entries = ["<DL><p>"] <> entries <> ["</DL><p>"]

-- | The article is one line, because its title contains no line break.
bookmark :: Article -> Text
bookmark article = "<DT><A" <> Text.concat [" " <> name <> "=\"" <> escape value <> "\"" | (name, value) <- attributes] <> ">" <> escape (renderTitle (articleTitle article)) <> "</A>"
  where
    attributes =
        [ ("HREF", renderWebUrl (articleUrl article))
        , ("ADD_DATE", Text.pack (show (floor (utcTimeToPOSIXSeconds (articleCreatedAt article)) :: Integer)))
        , ("TOREAD", if articleState article == Unread then "1" else "0")
        ]
            <> [("TAGS", Text.intercalate "," (map renderTag tags)) | let tags = tagList (articleTags article), not (null tags)]

escape :: Text -> Text
escape = Text.concatMap $ \case
    '&' -> "&amp;"
    '<' -> "&lt;"
    '>' -> "&gt;"
    '"' -> "&quot;"
    '\'' -> "&#39;"
    other -> Text.singleton other

------------------------------------------------------------------------
-- Reading
------------------------------------------------------------------------

-- | The strict fields let whoever evaluates a bookmark know that all of its values have been read.
data Bookmark = Bookmark
    { bookmarkLine :: !Int
    , bookmarkUrl :: !WebUrl
    , bookmarkTitle :: !Title
    -- ^ The URL if the file contains no valid title, or the start of one that is too long.
    , bookmarkTags :: !Tags
    , bookmarkState :: !ArticleState
    -- ^ Unread, unless the file says otherwise.
    , bookmarkTime :: !(Maybe UTCTime)
    -- ^ It can be in the future.
    , bookmarkLosses :: ![Loss]
    }

-- | What the file contains but an article can’t have.
data Loss = LostTitle | LostTags
    deriving stock (Eq, Show)

-- | A bookmark that is broken or incomplete, or whose URL is invalid.
data Unusable = Unusable
    { unusableLine :: !Int
    , unusableTitle :: !(Maybe Title)
    , unusableAddress :: !(Maybe Title)
    -- ^ The starts of its title and its address, by which somebody can recognize it, as far as a page can show them.
    }

-- | Why a file can’t be used at all.
data FileError
    = -- | It doesn’t begin with the name of the format.
      OtherFormat
    | NoBookmarks
    | TooManyBookmarks
    deriving stock (Eq, Show)

-- | At most 20,000 bookmarks. Each is read when it is evaluated.
readBookmarkFile :: ByteString -> Either FileError [Either Unusable Bookmark]
readBookmarkFile file
    | not ("netscape-bookmark-file" `ByteString.isInfixOf` Char8.map toLower (ByteString.take 1000 file)) = Left OtherFormat
    | null entries = Left NoBookmarks
    | not (null (drop 20000 entries)) = Left TooManyBookmarks
    | otherwise = Right entries
  where
    entries = search 1 file
    search !line text = case breakTag ["a"] text of
        Nothing -> []
        Just (before, element) ->
            let start = line + Char8.count '\n' before
                (found, rest) = readElement start (ByteString.drop 2 element)
                end = start + Char8.count '\n' (ByteString.dropEnd (ByteString.length rest) element)
             in found <> search end rest

-- | The bookmark of an element, if it is one, and where the search goes on, given its line and what follows the name of the tag.
readElement :: Int -> ByteString -> ([Either Unusable Bookmark], ByteString)
readElement line element = case readAttributes [] element of
    Left rest -> ([Left (Unusable line Nothing Nothing)], rest)
    Right (attributes, content) -> case breakTag ["/a", "a", "dt", "dd", "dl", "/dl", "h3", "hr"] content of
        -- The file is incomplete, and could contain more of this title.
        Nothing -> ([unusable Nothing href | ("HREF", href) <- attributes], "")
        Just (written, rest) ->
            let title = if Char8.map toLower (ByteString.take 3 rest) == "</a" then Just written else Nothing
             in ([maybe (unusable title href) Right (toBookmark line attributes title href) | ("HREF", href) <- attributes], rest)
  where
    unusable title address = Left (Unusable line (title >>= start) (start address))
    start written = readText written >>= rightToMaybe . shortTitle 100

-- | The first value of each attribute that matters, and what follows the tag, or the rest of a broken one.
readAttributes :: [(ByteString, ByteString)] -> ByteString -> Either ByteString ([(ByteString, ByteString)], ByteString)
readAttributes known text = case tagPart text of
    EndOfTag rest -> Right (known, rest)
    EndOfText -> Left ""
    Attribute written value rest
        | ByteString.null rest || Char8.elem '<' (written <> beforeQuote) || Char8.elem '\n' value || isGlued -> Left text
        | name `elem` ["HREF", "ADD_DATE", "TOREAD", "TAGS"] && name `notElem` map fst known -> readAttributes ((name, value) : known) rest
        | otherwise -> readAttributes known rest
      where
        name = Char8.map toUpper written
        passed = ByteString.dropEnd (ByteString.length rest) text
        beforeQuote = Char8.takeWhile (not . isQuote) passed
        isGlued = any (isQuote . snd) (Char8.unsnoc passed) && not (any (endsName . fst) (Char8.uncons rest))
        isQuote c = c == '"' || c == '\''

toBookmark :: Int -> [(ByteString, ByteString)] -> Maybe ByteString -> ByteString -> Maybe Bookmark
toBookmark line attributes content href = do
    url <- readText href >>= rightToMaybe . parseWebUrl . Text.strip
    let written = content >>= readText
        (title, lostTitle) = case mkTitle <$> written of
            Just (Right valid) -> (valid, False)
            Just (Left EmptyTitle) -> (urlTitle url, False)
            _ -> (fromMaybe (urlTitle url) (written >>= rightToMaybe . shortTitle 500), True)
        (tags, lostTags) = maybe (noTags, False) (maybe (noTags, True) firstTags . readText) (lookup "TAGS" attributes)
    pure
        Bookmark
            { bookmarkLine = line
            , bookmarkUrl = url
            , bookmarkTitle = title
            , bookmarkTags = tags
            , bookmarkState = if lookup "TOREAD" attributes == Just "0" then Read else Unread
            , bookmarkTime = lookup "ADD_DATE" attributes >>= readTime
            , bookmarkLosses = [LostTitle | lostTitle] <> [LostTags | lostTags]
            }

-- | The start of a text as a title with at most this many characters.
shortTitle :: Int -> Text -> Either TitleError Title
shortTitle size text = mkTitle (if Text.compareLength stripped size == GT then Text.take (size - 1) stripped <> "…" else stripped)
  where
    stripped = Text.strip text

-- | Resolving the references of a longer text could take a hundred times its size in memory.
readText :: ByteString -> Maybe Text
readText bytes = do
    guard (ByteString.length bytes <= 65536)
    resolveReferences <$> rightToMaybe (decodeUtf8' bytes)

-- | A time in seconds. Chromium writes zero for an unknown one, and a number with more digits has another unit.
readTime :: ByteString -> Maybe UTCTime
readTime digits = do
    guard (Char8.all isDigit digits && ByteString.length digits <= 11)
    (seconds, _) <- Char8.readInteger digits
    guard (seconds > 0)
    pure (posixSecondsToUTCTime (fromInteger seconds))

{- | The articles for bookmarks that are added now.
A bookmark without a time, or with one in the future, gets this one.
The times differ by some microseconds, so that articles whose bookmarks have equal ones keep the order of the file.
-}
bookmarkedArticles :: UTCTime -> [(ArticleId, Bookmark)] -> [Article]
bookmarkedArticles now bookmarks = zipWith article (reverse [0 .. longest]) bookmarks
  where
    longest = length bookmarks - 1
    article delay (identifier, Bookmark{..}) =
        retag bookmarkTags . setReadState bookmarkState . newArticle identifier bookmarkTitle bookmarkUrl $
            after delay (fromMaybe (after (negate longest) now) (mfilter (<= now) bookmarkTime))
    after microseconds = addUTCTime (fromIntegral microseconds / 1000000)

rightToMaybe :: Either err a -> Maybe a
rightToMaybe = either (const Nothing) Just
