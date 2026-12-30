{- |
Module      : Eselsohr.Markup
Description : Tags, attributes, and character references in untrusted HTML

These are the parts of a search in HTML, and no parser, which would also have to know what each element can contain.
They accept every input and take time in proportion to what they pass over.

Character references stay as they are unless they are numeric or in a list of common names, and end with a semicolon.
-}
module Eselsohr.Markup
    ( -- * Tags
      breakTag
    , TagPart (..)
    , tagPart
    , afterTag
    , endsName

      -- * Character references
    , resolveReferences
    ) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Char (chr, digitToInt, isAsciiLower, isAsciiUpper, isDigit, isHexDigit, toLower)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text

------------------------------------------------------------------------
-- Tags
------------------------------------------------------------------------

{- | Split before the first tag with one of these names, whatever stands around it.
The names are in lower case, and that of an end tag starts with a slash.

> breakTag ["/a"] "Fish</A>" == Just ("Fish", "</A>")
-}
breakTag :: [ByteString] -> ByteString -> Maybe (ByteString, ByteString)
breakTag names text = search 0
  where
    longest = maximum (0 : map ByteString.length names)

    search start = do
        found <- (start +) <$> Char8.elemIndex '<' (ByteString.drop start text)
        if isTag (ByteString.take (longest + 1) (ByteString.drop (found + 1) text))
            then Just (ByteString.splitAt found text)
            else search (found + 1)

    -- The first character can be the slash, and something has to follow the name.
    isTag beginning =
        let size = 1 + ByteString.length (Char8.takeWhile (not . endsName) (ByteString.drop 1 beginning))
         in size < ByteString.length beginning && Char8.map toLower (ByteString.take size beginning) `elem` names

data TagPart
    = -- | A name as it is written, a value without its quotes, which is empty if there is none, and what follows.
      Attribute ByteString ByteString ByteString
    | -- | What follows the tag.
      EndOfTag ByteString
    | -- | The tag has no end.
      EndOfText

-- | The first part of what follows the name or an attribute of a tag. A @>@ in quotes doesn’t end the tag.
tagPart :: ByteString -> TagPart
tagPart text = case Char8.uncons part of
    Nothing -> EndOfText
    Just ('>', rest) -> EndOfTag rest
    Just _ -> maybe (Attribute name "" next) (uncurry (Attribute name) . attributeValue . Char8.dropWhile isBlank) (ByteString.stripPrefix "=" next)
  where
    part = Char8.dropWhile (\c -> isBlank c || c == '/') text
    -- The first character belongs to the name, whatever it is.
    nameLength = 1 + ByteString.length (Char8.takeWhile (\c -> not (endsName c) && c /= '=') (ByteString.drop 1 part))
    (name, afterName) = ByteString.splitAt nameLength part
    next = Char8.dropWhile isBlank afterName

-- | A value without quotes also ends at a @<@, unlike in a browser, so that a search which starts again at each tag doesn’t pass the same value for each of them.
attributeValue :: ByteString -> (ByteString, ByteString)
attributeValue text = case Char8.uncons text of
    Just (quote, quoted) | quote `elem` ("\"'" :: String) -> ByteString.drop 1 <$> Char8.break (== quote) quoted
    _ -> Char8.break (\c -> isBlank c || c `elem` ['<', '>']) text

-- | What follows a tag, given the part after its name.
afterTag :: ByteString -> ByteString
afterTag text = case tagPart text of
    Attribute _ _ rest -> afterTag rest
    EndOfTag rest -> rest
    EndOfText -> ""

-- | Whether a character stands after the name of a tag.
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

reference :: Text -> Maybe Char
reference name = case Text.stripPrefix "#" name of
    Nothing -> lookup name namedCharacters
    Just number -> do
        let (base, isValid, digits) = maybe (10, isDigit, number) (16,isHexDigit,) (Text.stripPrefix "x" (Text.toLower number))
            -- A number with thousands of digits stays small.
            code = Text.foldl' (\value digit -> min 0x110000 (base * value + digitToInt digit)) 0 digits
        guard (not (Text.null digits) && Text.all isValid digits && code <= 0x10FFFF)
        pure (fromMaybe (chr code) (lookup code windows1252))

-- | The numbers that HTML reads as Windows-1252, since they would otherwise be control characters.
windows1252 :: [(Int, Char)]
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
