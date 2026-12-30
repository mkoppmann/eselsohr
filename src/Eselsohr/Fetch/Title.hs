{- |
Module      : Eselsohr.Fetch.Title
Description : The title of an HTML page

'pageTitle' returns the text of the first @title@ element that isn’t in a comment, an attribute value, or an element such as @script@ or @svg@.
A wrong title is the worst that an untrusted page can cause, so this is a search instead of a parser for HTML, and it takes time in proportion to the size of the page.
A page with a mistake that browsers repair can therefore have no title or another one than in a browser, and so can XHTML in which an empty element such as @script@ has no end tag.

The text has to be UTF-8, whatever encoding the page declares, because a wrong guess would give an unreadable title.
There is no title if the text breaks the rules of 'Eselsohr.Article.mkTitle' or if the end of the element is missing, for example because only a part of the page was read.

> pageTitle "<title>Fish &amp; Chips</title>"
-}
module Eselsohr.Fetch.Title (pageTitle) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isAsciiLower, isAsciiUpper, toLower)
import Data.Text.Encoding (decodeUtf8')
import Eselsohr.Article (Title, mkTitle)
import Eselsohr.Markup (afterTag, breakTag, endsName, resolveReferences)

pageTitle :: ByteString -> Maybe Title
pageTitle page = do
    content <- titleContent 0 page
    -- A longer text can only be a title if it has thousands of references, and resolving them can take a hundred times its size in memory.
    guard (ByteString.length content <= 16384)
    text <- rightToMaybe (decodeUtf8' content)
    rightToMaybe (mkTitle (resolveReferences text))

rightToMaybe :: Either err a -> Maybe a
rightToMaybe = either (const Nothing) Just

-- | What stands between the tags of the first title element that is outside of these many images and templates.
titleContent :: Int -> ByteString -> Maybe ByteString
titleContent !depth page = do
    (_, markup) <- Char8.uncons (Char8.dropWhile (/= '<') page)
    (first, rest) <- Char8.uncons markup
    case first of
        -- A comment can end with the dashes that start it.
        '!' | "--" `ByteString.isPrefixOf` rest -> titleContent depth (snd (ByteString.breakSubstring "-->" rest))
        '/' | startsName rest -> end (Char8.break endsName rest)
        _
            | startsName markup -> start (Char8.break endsName markup)
            | first `elem` ("!?/" :: String) -> titleContent depth (Char8.dropWhile (/= '>') rest)
            | otherwise -> titleContent depth markup
  where
    startsName = maybe False (isLetter . fst) . Char8.uncons
    isLetter c = isAsciiLower c || isAsciiUpper c

    start (written, attributes)
        | name == "title" && depth == 0 = fst <$> content
        | name `elem` opaque = content >>= titleContent depth . snd
        | name `elem` separate = titleContent (depth + 1) (afterTag attributes)
        | otherwise = titleContent depth (afterTag attributes)
      where
        name = Char8.map toLower written
        content = breakTag ["/" <> name] (afterTag attributes)

    end (written, attributes)
        | Char8.map toLower written `elem` separate = titleContent (max 0 (depth - 1)) (afterTag attributes)
        | otherwise = titleContent depth (afterTag attributes)

-- | Elements in which a tag is text.
opaque :: [ByteString]
opaque = ["iframe", "noembed", "noframes", "noscript", "script", "style", "textarea", "xmp"]

-- | Elements that contain other ones, but no title of the page.
separate :: [ByteString]
separate = ["svg", "template"]
