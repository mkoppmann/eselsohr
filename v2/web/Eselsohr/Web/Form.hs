{- |
Module      : Eselsohr.Web.Form
Description : Decoding and validating the submitted forms

The decoders read the fields of an @application/x-www-form-urlencoded@ body.
Only @&@ separates fields, a missing field counts as empty, other fields such as @_method@ or @goto@ are ignored, and a field that is not UTF-8 text makes the whole body undecodable.

'decodeAddForm' reads the @url@ and @title@ fields.
'validateAdd' checks both values with the domain constructors, after trimming surrounding whitespace from the URL, and reports every field that fails as a t'FieldProblem'.
An t'AddInput' keeps the submitted text and its problems so that the add form can show them again; 'emptyAddInput' is the form before any submission.

'decodeTitleForm' reads the @article@, @revision@, and @title@ fields of an edit.
The server renders the first two into the form, so a body in which they are malformed is undecodable, whereas the title stays the text that the holder typed.
A t'RejectedTitle' pairs such an edit with the reason it was not applied, so that the article’s form can show it again.
-}
module Eselsohr.Web.Form
    ( -- * Adding articles
      AddInput (..)
    , FieldProblem (..)
    , emptyAddInput
    , decodeAddForm
    , validateAdd

      -- * Changing titles
    , TitleInput (..)
    , TitleProblem (..)
    , RejectedTitle (..)
    , decodeTitleForm
    ) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Data.Text.Read (decimal)
import Eselsohr.Article (Title, mkTitle)
import Eselsohr.Id (ArticleId, parseArticleId)
import Eselsohr.Store (Revision (..))
import Eselsohr.WebUrl (WebUrl, parseWebUrl)
import Network.HTTP.Types (SimpleQuery, urlDecode)

------------------------------------------------------------------------
-- Adding articles
------------------------------------------------------------------------

data FieldProblem = InvalidUrl | InvalidTitle
    deriving stock (Eq, Show)

data AddInput = AddInput
    { inputUrl :: Text
    , inputTitle :: Text
    , inputProblems :: [FieldProblem]
    }
    deriving stock (Eq, Show)

emptyAddInput :: AddInput
emptyAddInput = AddInput "" "" []

-- | The URL and title fields, or 'Nothing' when a field is not UTF-8 text.
decodeAddForm :: ByteString -> Maybe (Text, Text)
decodeAddForm body = (,) <$> textField "url" fields <*> textField "title" fields
  where
    fields = formFields body

validateAdd :: Text -> Text -> Either [FieldProblem] (WebUrl, Title)
validateAdd url title = case (parseWebUrl (Text.strip url), mkTitle title) of
    (Right validUrl, Right validTitle) -> Right (validUrl, validTitle)
    (urlResult, titleResult) -> Left ([InvalidUrl | isLeft urlResult] <> [InvalidTitle | isLeft titleResult])

------------------------------------------------------------------------
-- Changing titles
------------------------------------------------------------------------

-- | A submitted title for an article that the holder saw at a revision.
data TitleInput = TitleInput
    { titleArticle :: ArticleId
    , titleRevision :: Revision
    , titleText :: Text
    }
    deriving stock (Eq, Show)

-- | The title is not valid, or the article changed or disappeared after the holder saw it.
data TitleProblem = TitleInvalid | TitleStale
    deriving stock (Eq, Show)

data RejectedTitle = RejectedTitle TitleInput TitleProblem
    deriving stock (Eq, Show)

-- | The fields of a title edit, or 'Nothing' when one is not UTF-8 text or the article or revision is malformed.
decodeTitleForm :: ByteString -> Maybe TitleInput
decodeTitleForm body =
    TitleInput
        <$> (textField "article" fields >>= either (const Nothing) Just . parseArticleId)
        <*> (textField "revision" fields >>= parseRevision)
        <*> textField "title" fields
  where
    fields = formFields body

-- The length limit bounds the parsing and admits every stored revision; the Store checks the range.
parseRevision :: Text -> Maybe Revision
parseRevision text
    | Text.compareLength text 19 == GT = Nothing
    | Right (number, "") <- decimal text = Just (Revision number)
    | otherwise = Nothing

------------------------------------------------------------------------
-- Fields
------------------------------------------------------------------------

-- | The decoded names and values of a form body; 'Network.HTTP.Types.parseSimpleQuery' would also split it at semicolons.
formFields :: ByteString -> SimpleQuery
formFields = map field . Char8.split '&'
  where
    field pair =
        let (name, value) = Char8.break (== '=') pair
         in (decode name, decode (ByteString.drop 1 value))
    decode = urlDecode True

-- | The first field of the name, empty when it is missing, or 'Nothing' when it is not UTF-8 text.
textField :: ByteString -> SimpleQuery -> Maybe Text
textField name = maybe (Just "") (either (const Nothing) Just . decodeUtf8') . lookup name
