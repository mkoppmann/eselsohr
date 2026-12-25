{- |
Module      : Eselsohr.Article
Description : Articles, validated titles and tags, and pure edits

An t'Article' contains an identifier, title, bookmark URL, tags, read state, and creation time.

'mkTitle' constructs validated titles by normalizing whitespace and checking input limits and characters.
A title contains at least one visible character, because it is also the text of the link to its article.
'urlTitle' is the title of an article for which nobody entered or found one.

A t'Tag' is a short text that several articles can share, such as their topic.
'mkTag' checks it like a title and writes it in lower case, because phones capitalize the first letter of a field and one topic would otherwise get two tags.
It contains no comma, which separates tags where several of them stand in one text.
t'Tags' are those of one article, each of them once.
'parseTags' reads them from such a text, in which empty places don’t count, and 'renderTags' writes them in a fixed order, so equal tags have equal texts.

> (renderTags <$> parseTags "Security,  functional  programming,,security") == Right "functional programming, security"

'newArticle' creates an unread article without tags from the supplied values.

'rename', 'retag', and 'setReadState' change only their corresponding field, preserving the remaining article data.
A t'Change' names one of the first two with its new value, and 'applyChange' applies it, so that one edit can consist of several.
-}
module Eselsohr.Article
    ( -- * Titles
      Title
    , TitleError (..)
    , mkTitle
    , urlTitle
    , renderTitle

      -- * Tags
    , Tag
    , TagError (..)
    , mkTag
    , renderTag
    , Tags
    , noTags
    , parseTags
    , renderTags
    , tagList

      -- * Articles
    , ArticleState (..)
    , Article (..)
    , newArticle
    , rename
    , retag
    , setReadState
    , Change (..)
    , applyChange
    ) where

import Data.Char (isControl, isSpace)
import Data.Ix (inRange)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Eselsohr.Id (ArticleId)
import Eselsohr.WebUrl (WebUrl, renderWebUrl)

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
    | Text.compareLength normalized maxTitleLength == GT = Left TitleTooLong
    | otherwise = Right (Title normalized)
  where
    normalized = Text.intercalate " " . filter (not . Text.null) $ Text.split isWhitespace input

-- | The URL, or its beginning if it is too long. Every rule for titles allows this, because a URL consists of visible ASCII characters.
urlTitle :: WebUrl -> Title
urlTitle = Title . Text.take maxTitleLength . renderWebUrl

maxTitleLength :: Int
maxTitleLength = 500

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
-- Tags
------------------------------------------------------------------------

newtype Tag = Tag Text
    deriving stock (Eq, Ord, Show)

data TagError
    = -- | The text shows nothing.
      EmptyTag
    | InvalidTag
    | TooManyTags
    | TagInputTooLong
    deriving stock (Eq, Show)

-- | A tag of at most 50 characters without a comma, which is normalized and checked like a title and written in lower case.
mkTag :: Text -> Either TagError Tag
mkTag input = case Text.toLower . renderTitle <$> mkTitle input of
    Right tag | Text.compareLength tag 50 /= GT && Text.all (/= ',') tag -> Right (Tag tag)
    Left EmptyTitle -> Left EmptyTag
    _ -> Left InvalidTag

renderTag :: Tag -> Text
renderTag (Tag tag) = tag

-- | At most 10 different tags.
newtype Tags = Tags (Set Tag)
    deriving stock (Eq, Show)

noTags :: Tags
noTags = Tags Set.empty

-- | The tags between the commas of a text.
parseTags :: Text -> Either TagError Tags
parseTags input
    | Text.compareLength input 4096 == GT = Left TagInputTooLong
    | otherwise = do
        tags <- Set.fromList <$> sequence (filter (/= Left EmptyTag) (map mkTag (Text.split (== ',') input)))
        if Set.size tags > 10 then Left TooManyTags else Right (Tags tags)

-- | The tags in the order of their characters, separated by a comma and a space.
renderTags :: Tags -> Text
renderTags = Text.intercalate ", " . map renderTag . tagList

tagList :: Tags -> [Tag]
tagList (Tags tags) = Set.toAscList tags

------------------------------------------------------------------------
-- Articles
------------------------------------------------------------------------

data ArticleState = Unread | Read
    deriving stock (Eq, Show)

data Article = Article
    { articleId :: ArticleId
    , articleTitle :: Title
    , articleUrl :: WebUrl
    , articleTags :: Tags
    , articleState :: ArticleState
    , articleCreatedAt :: UTCTime
    }
    deriving stock (Eq)

newArticle :: ArticleId -> Title -> WebUrl -> UTCTime -> Article
newArticle identifier title url = Article identifier title url noTags Unread

rename :: Title -> Article -> Article
rename title article = article{articleTitle = title}

retag :: Tags -> Article -> Article
retag tags article = article{articleTags = tags}

setReadState :: ArticleState -> Article -> Article
setReadState state article = article{articleState = state}

-- | A new title or new tags for an article.
data Change = NewTitle Title | NewTags Tags
    deriving stock (Eq, Show)

applyChange :: Change -> Article -> Article
applyChange = \case
    NewTitle title -> rename title
    NewTags tags -> retag tags
