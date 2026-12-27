{- |
Module      : Characters
Description : Kinds of characters that the rules for titles and URLs name
-}
module Characters (whitespace, controls, invisible) where

import Data.Char (chr)

-- | The characters with the Unicode property White_Space.
whitespace :: [Char]
whitespace = map chr $ [9 .. 13] <> [32, 133, 160, 5760] <> [8192 .. 8202] <> [8232, 8233, 8239, 8287, 12288]

-- | The control characters that aren’t whitespace.
controls :: [Char]
controls = filter (`notElem` whitespace) (map chr ([0 .. 31] <> [127 .. 159]))

-- | The first and the last character of each range that shows nothing by itself.
invisible :: [Char]
invisible = "\xad\x34f\x61c\x115f\x1160\x17b4\x17b5\x180b\x180f\x200b\x200f\x202a\x202e\x2060\x206f\x2800\x3164\xfe00\xfe0f\xfeff\xffa0\xfff0\xfffb\x1bca0\x1bca3\x1d173\x1d17a\xe0000\xe0fff"
