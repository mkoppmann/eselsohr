{- |
Module      : Eselsohr.Fetch.Title
Description : The title of an HTML page

'pageTitle' returns the text of the first @title@ element of a page, which browsers show too.
It skips comments, attribute values, and the content of elements such as @script@ and @svg@, which can contain other titles.
Apart from these, it knows nothing about the structure of a page, so the element may be anywhere.
A page with a mistake that browsers repair, for example an image without an end, can have no title or another one than in a browser, and so can XHTML in which an empty element such as @script@ has no end tag.

The page is untrusted, and a wrong title is the worst that it can cause.
So this is a search instead of a parser for HTML, and it takes time in proportion to the size of the page, whatever the page contains.

The text has to be UTF-8, whatever encoding the page declares, because a wrong guess would give an unreadable title.
Character references are replaced if they are numeric or in a list of common names, and the others stay as they are.
The result is a t'Title' and follows the same rules as one that a holder enters, so there is none if the text is empty or too long.
There is also none if the end of the element is missing, for example because only a part of the page was read.

> pageTitle "<title>Fish &amp; Chips</title>"
-}
module Eselsohr.Fetch.Title (pageTitle) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Char (chr, isAsciiLower, isAsciiUpper, isDigit, toLower)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Data.Text.Read (decimal, hexadecimal)
import Eselsohr.Article (Title, mkTitle)

pageTitle :: ByteString -> Maybe Title
pageTitle page = do
    content <- titleContent 0 page
    -- A longer text can only be a title if it has thousands of references, and resolving them can take a hundred times its size in memory.
    guard (ByteString.length content <= 16384)
    text <- rightToMaybe (decodeUtf8' content)
    rightToMaybe (mkTitle (resolveReferences text))

rightToMaybe :: Either err a -> Maybe a
rightToMaybe = either (const Nothing) Just

------------------------------------------------------------------------
-- Tags
------------------------------------------------------------------------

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
        content = breakEndTag name (afterTag attributes)

    end (written, attributes)
        | Char8.map toLower written `elem` separate = titleContent (max 0 (depth - 1)) (afterTag attributes)
        | otherwise = titleContent depth (afterTag attributes)

-- | Elements in which a tag is text.
opaque :: [ByteString]
opaque = ["iframe", "noembed", "noframes", "noscript", "script", "style", "textarea", "xmp"]

-- | Elements that contain other ones, but no title of the page.
separate :: [ByteString]
separate = ["svg", "template"]

-- | Split a text before the first end tag with this name, if there is one.
breakEndTag :: ByteString -> ByteString -> Maybe (ByteString, ByteString)
breakEndTag name text = search 0
  where
    search start
        | ByteString.null found = Nothing
        | Char8.map toLower written == name && maybe False (endsName . fst) (Char8.uncons next) = Just (ByteString.splitAt end text)
        | otherwise = search (end + 2)
      where
        (before, found) = ByteString.breakSubstring "</" (ByteString.drop start text)
        end = start + ByteString.length before
        (written, next) = ByteString.splitAt (ByteString.length name) (ByteString.drop 2 found)

-- | What follows a tag, given the part after its name. A @>@ in quotes doesn’t end the tag.
afterTag :: ByteString -> ByteString
afterTag attributes = case Char8.uncons (Char8.dropWhile (\c -> isBlank c || c == '/') attributes) of
    Nothing -> ""
    Just ('>', next) -> next
    Just (_, rest) ->
        let next = Char8.dropWhile isBlank (Char8.dropWhile (\c -> not (endsName c) && c /= '=') rest)
         in afterTag (maybe next (afterValue . Char8.dropWhile isBlank) (ByteString.stripPrefix "=" next))
  where
    afterValue value = case Char8.uncons value of
        Just (quote, quoted) | quote `elem` ("\"'" :: String) -> ByteString.drop 1 (Char8.dropWhile (/= quote) quoted)
        _ -> Char8.dropWhile (\c -> not (isBlank c) && c /= '>') value

endsName :: Char -> Bool
endsName c = isBlank c || c == '/' || c == '>'

isBlank :: Char -> Bool
isBlank c = c `elem` (" \t\n\f\r" :: String)

------------------------------------------------------------------------
-- Character references
------------------------------------------------------------------------

resolveReferences :: Text -> Text
resolveReferences = Text.concat . pieces
  where
    pieces text = case Text.breakOn "&" text of
        (before, "") -> [before]
        (before, found) ->
            let (name, rest) = Text.span (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c == '#') (Text.drop 1 found)
                resolved = (,) <$> reference name <*> Text.stripPrefix ";" rest
             in before : maybe (["&", name] <> pieces rest) (\(c, next) -> Text.singleton c : pieces next) resolved

-- | The character with this name or number.
reference :: Text -> Maybe Char
reference name = case Text.stripPrefix "#" name of
    Nothing -> lookup name namedCharacters
    Just number -> do
        let digits = Text.toLower number
        (code, rest) <- rightToMaybe (maybe (decimal digits) hexadecimal (Text.stripPrefix "x" digits))
        -- The function for hexadecimal numbers also accepts a prefix of its own.
        guard (Text.null rest && code <= 0x10FFFF && not ("x0x" `Text.isPrefixOf` digits))
        pure (fromMaybe (chr (fromInteger code)) (lookup code windows1252))

-- | The numbers that HTML reads as Windows-1252, since they would otherwise be control characters.
windows1252 :: [(Integer, Char)]
windows1252 = zip [0x80 ..] "€\x81‚ƒ„…†‡ˆ‰Š‹Œ\x8dŽ\x8f\x90‘’“”•–—˜™š›œ\x9džŸ"

-- | The names for the characters of XML and Latin-1, and for the usual punctuation.
namedCharacters :: [(Text, Char)]
namedCharacters =
    zip (Text.words latin1) ['\xA0' ..]
        <> [("amp", '&'), ("lt", '<'), ("gt", '>'), ("quot", '"'), ("apos", '\'')]
        <> [("ndash", '–'), ("mdash", '—'), ("lsquo", '‘'), ("rsquo", '’'), ("sbquo", '‚'), ("ldquo", '“'), ("rdquo", '”'), ("bdquo", '„')]
        <> [("lsaquo", '‹'), ("rsaquo", '›'), ("bull", '•'), ("hellip", '…'), ("trade", '™'), ("euro", '€')]
  where
    latin1 =
        "nbsp iexcl cent pound curren yen brvbar sect uml copy ordf laquo not shy reg macr \
        \deg plusmn sup2 sup3 acute micro para middot cedil sup1 ordm raquo frac14 frac12 frac34 iquest \
        \Agrave Aacute Acirc Atilde Auml Aring AElig Ccedil Egrave Eacute Ecirc Euml Igrave Iacute Icirc Iuml \
        \ETH Ntilde Ograve Oacute Ocirc Otilde Ouml times Oslash Ugrave Uacute Ucirc Uuml Yacute THORN szlig \
        \agrave aacute acirc atilde auml aring aelig ccedil egrave eacute ecirc euml igrave iacute icirc iuml \
        \eth ntilde ograve oacute ocirc otilde ouml divide oslash ugrave uacute ucirc uuml yacute thorn yuml"
