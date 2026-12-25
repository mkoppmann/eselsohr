{- |
Module      : Eselsohr.Article
Description : Articles, validated titles, and pure edits

An t'Article' contains an identifier, title, bookmark URL, read state, and creation time.

'mkTitle' constructs validated titles by normalizing whitespace and checking input limits and characters.
A title contains at least one visible character, because it is also the text of the link to its article.
'newArticle' creates an unread article from the supplied values.

'rename' and 'setReadState' change only their corresponding field, preserving the remaining article data.
-}
module Eselsohr.Article
    ( -- * Titles
      Title
    , TitleError (..)
    , mkTitle
    , renderTitle

      -- * Articles
    , ArticleState (..)
    , Article (..)
    , newArticle
    , rename
    , setReadState
    ) where

import Data.Char (isControl, isSpace)
import Data.Ix (inRange)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Eselsohr.Id (ArticleId)
import Eselsohr.WebUrl (WebUrl)

------------------------------------------------------------------------
-- Titles
------------------------------------------------------------------------

newtype Title = Title Text
    deriving stock (Eq, Show)

data TitleError
    = TitleInputTooLong
    | EmptyTitle
    | TitleTooLong
    | InvalidTitleCharacter
    deriving stock (Eq, Show)

-- | Normalize Unicode whitespace without changing other characters.
mkTitle :: Text -> Either TitleError Title
mkTitle input
    | Text.compareLength input 4096 == GT = Left TitleInputTooLong
    | Text.any (\c -> isControl c && not (isWhitespace c)) input = Left InvalidTitleCharacter
    | Text.all (\c -> c == ' ' || isInvisible c) normalized = Left EmptyTitle
    | Text.compareLength normalized 500 == GT = Left TitleTooLong
    | otherwise = Right (Title normalized)
  where
    normalized = Text.intercalate " " . filter (not . Text.null) $ Text.split isWhitespace input

-- Data.Char.isSpace excludes these three Unicode White_Space characters.
isWhitespace :: Char -> Bool
isWhitespace c = isSpace c || c `elem` ['\x85', '\x2028', '\x2029']

{- | Whether a character is known to show nothing by itself, such as a zero-width space or a Hangul filler.
These are Unicode’s default ignorable code points, the interlinear annotation characters, and the blank braille pattern; whether a font shows any other character is up to the font.
The ranges are written out, because a stored title must stay valid with a newer version of Unicode.
-}
isInvisible :: Char -> Bool
isInvisible c = any (`inRange` c) ranges
  where
    ranges =
        [ ('\xAD', '\xAD')
        , ('\x34F', '\x34F')
        , ('\x61C', '\x61C')
        , ('\x115F', '\x1160')
        , ('\x17B4', '\x17B5')
        , ('\x180B', '\x180F')
        , ('\x200B', '\x200F')
        , ('\x202A', '\x202E')
        , ('\x2060', '\x206F')
        , ('\x2800', '\x2800')
        , ('\x3164', '\x3164')
        , ('\xFE00', '\xFE0F')
        , ('\xFEFF', '\xFEFF')
        , ('\xFFA0', '\xFFA0')
        , ('\xFFF0', '\xFFFB')
        , ('\x1BCA0', '\x1BCA3')
        , ('\x1D173', '\x1D17A')
        , ('\xE0000', '\xE0FFF')
        ]

renderTitle :: Title -> Text
renderTitle (Title title) = title

------------------------------------------------------------------------
-- Articles
------------------------------------------------------------------------

data ArticleState = Unread | Read
    deriving stock (Eq, Show)

data Article = Article
    { articleId :: ArticleId
    , articleTitle :: Title
    , articleUrl :: WebUrl
    , articleState :: ArticleState
    , articleCreatedAt :: UTCTime
    }
    deriving stock (Eq)

newArticle :: ArticleId -> Title -> WebUrl -> UTCTime -> Article
newArticle identifier title url = Article identifier title url Unread

rename :: Title -> Article -> Article
rename title article = article{articleTitle = title}

setReadState :: ArticleState -> Article -> Article
setReadState state article = article{articleState = state}
