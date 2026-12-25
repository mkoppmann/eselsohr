{- |
Module      : Eselsohr.BookmarkFile
Description : Articles in a file that browsers and bookmark managers import

'renderBookmarkFile' writes articles in the format in which browsers exchange bookmarks, encoded as UTF-8.
This format is HTML that goes back to Netscape and has no specification, so the file only uses what browsers and bookmark managers write themselves.
Chromium finds one bookmark in each line, and its time only if the names are in upper case.

The unread and the read articles are in two folders, because browsers store no read state.
The attribute @TOREAD@ repeats it for bookmark managers without folders, such as linkding.
A folder without articles is left out, and each folder keeps the order of the articles in the argument.

A bookmark contains the title, the URL, the tags, and the time of the addition in whole seconds, but not the identifier of the article.
Titles, URLs, and tags are escaped, so a text that somebody else chose stays one text, also if a browser shows the file as a page.
-}
module Eselsohr.BookmarkFile (renderBookmarkFile) where

import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Eselsohr.Article (Article (..), ArticleState (..), renderTag, renderTitle, tagList)
import Eselsohr.WebUrl (renderWebUrl)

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

-- | The line of an article, whose title contains no line break.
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
