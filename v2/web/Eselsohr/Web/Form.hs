{- |
Module      : Eselsohr.Web.Form
Description : Decoding and validating the submitted forms

The decoders read the fields of an @application/x-www-form-urlencoded@ body.
Only @&@ separates fields, a missing field counts as empty, other fields such as @_method@ or @goto@ are ignored, and a field that is not UTF-8 text makes the whole body undecodable.

'decodeAddForm' reads the @url@ and @title@ fields.
'validateAdd' checks both values with the domain constructors and reports every field that fails as a t'AddProblem'.
'parseSubmittedUrl' is its check of the URL, which trims surrounding whitespace first.
An t'AddInput' keeps the submitted text and its problems, which also include a URL that the collection already contains and a full collection, so that the add form can show them again; 'emptyAddInput' is the form before any submission.

'decodeTitleForm' reads the @article@, @revision@, and @title@ fields of an edit, and 'decodeStateForm' reads @article@, @revision@, and @state@, which is @read@ or @unread@.
The server renders all of them except the title into the form, so a body in which one of these is malformed is undecodable, whereas the title stays the text that the holder typed.
A t'RejectedEdit' is an edit that was not applied, so that the page can show the reason, and the title form a submitted title again.

'decodeDeleteForm' reads only the @article@ field, because a deletion applies to any revision.
-}
module Eselsohr.Web.Form
    ( -- * Adding articles
      AddInput (..)
    , AddProblem (..)
    , emptyAddInput
    , decodeAddForm
    , validateAdd
    , parseSubmittedUrl

      -- * Editing articles
    , TitleInput (..)
    , decodeTitleForm
    , StateInput (..)
    , decodeStateForm
    , RejectedEdit (..)
    , TitleProblem (..)
    , rejectedArticle

      -- * Deleting articles
    , decodeDeleteForm
    ) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Data.Text.Read (decimal)
import Eselsohr.Article (ArticleState (..), Title, mkTitle)
import Eselsohr.Id (ArticleId, parseArticleId)
import Eselsohr.Store (Revision (..))
import Eselsohr.WebUrl (WebUrl, WebUrlError, parseWebUrl)
import Network.HTTP.Types (SimpleQuery, urlDecode)

------------------------------------------------------------------------
-- Adding articles
------------------------------------------------------------------------

-- | A field is not valid, or the collection already contains the submitted URL or is full.
data AddProblem = InvalidUrl | InvalidTitle | StoredUrl | FullCollection
    deriving stock (Eq, Show)

data AddInput = AddInput
    { inputUrl :: Text
    , inputTitle :: Text
    , inputProblems :: [AddProblem]
    }
    deriving stock (Eq, Show)

emptyAddInput :: AddInput
emptyAddInput = AddInput "" "" []

-- | The URL and title fields, or 'Nothing' when a field is not UTF-8 text.
decodeAddForm :: ByteString -> Maybe (Text, Text)
decodeAddForm body = (,) <$> textField "url" body <*> textField "title" body

validateAdd :: Text -> Text -> Either [AddProblem] (WebUrl, Title)
validateAdd url title = case (parseSubmittedUrl url, mkTitle title) of
    (Right validUrl, Right validTitle) -> Right (validUrl, validTitle)
    (urlResult, titleResult) -> Left ([InvalidUrl | isLeft urlResult] <> [InvalidTitle | isLeft titleResult])

parseSubmittedUrl :: Text -> Either WebUrlError WebUrl
parseSubmittedUrl = parseWebUrl . Text.strip

------------------------------------------------------------------------
-- Editing articles
------------------------------------------------------------------------

-- | A submitted title for an article that the holder saw at a revision.
data TitleInput = TitleInput
    { titleArticle :: ArticleId
    , titleRevision :: Revision
    , titleText :: Text
    }
    deriving stock (Eq, Show)

-- | The fields of a title edit, or 'Nothing' when one is not UTF-8 text or the article or revision is malformed.
decodeTitleForm :: ByteString -> Maybe TitleInput
decodeTitleForm body = TitleInput <$> articleField body <*> revisionField body <*> textField "title" body

-- | A submitted read state for an article that the holder saw at a revision.
data StateInput = StateInput
    { stateArticle :: ArticleId
    , stateRevision :: Revision
    , stateChosen :: ArticleState
    }
    deriving stock (Eq, Show)

-- | The fields of a read-state edit, or 'Nothing' when one is malformed.
decodeStateForm :: ByteString -> Maybe StateInput
decodeStateForm body = StateInput <$> articleField body <*> revisionField body <*> (textField "state" body >>= parseState)
  where
    parseState = \case
        "read" -> Just Read
        "unread" -> Just Unread
        _ -> Nothing

-- | An edit that was not applied; a submitted read state is always valid, so it can only be stale.
data RejectedEdit = RejectedTitle TitleInput TitleProblem | StaleState ArticleId
    deriving stock (Eq, Show)

-- | The title is not valid, or the article changed or disappeared after the holder saw it.
data TitleProblem = TitleInvalid | TitleStale
    deriving stock (Eq, Show)

rejectedArticle :: RejectedEdit -> ArticleId
rejectedArticle = \case
    RejectedTitle input _ -> titleArticle input
    StaleState article -> article

revisionField :: ByteString -> Maybe Revision
revisionField body = textField "revision" body >>= parseRevision

-- The length limit bounds the parsing and admits every stored revision; the Store checks the range.
parseRevision :: Text -> Maybe Revision
parseRevision text
    | Text.compareLength text 19 == GT = Nothing
    | Right (number, "") <- decimal text = Just (Revision number)
    | otherwise = Nothing

------------------------------------------------------------------------
-- Deleting articles
------------------------------------------------------------------------

-- | The article to delete, or 'Nothing' when it is malformed.
decodeDeleteForm :: ByteString -> Maybe ArticleId
decodeDeleteForm = articleField

------------------------------------------------------------------------
-- Fields
------------------------------------------------------------------------

articleField :: ByteString -> Maybe ArticleId
articleField body = textField "article" body >>= either (const Nothing) Just . parseArticleId

-- | The first field of the name in a form body, empty when it is missing, or 'Nothing' when it is not UTF-8 text.
textField :: ByteString -> ByteString -> Maybe Text
textField name = maybe (Just "") (either (const Nothing) Just . decodeUtf8') . lookup name . formFields

{- | The decoded names and values of a form body; 'Network.HTTP.Types.parseSimpleQuery' would also split it at semicolons.
Each lookup reads the body again, because the list of a body with many short fields takes far more memory than the body, and anyone can send one without a valid bearer.
-}
formFields :: ByteString -> SimpleQuery
formFields = map field . Char8.split '&'
  where
    field pair =
        let (name, value) = Char8.break (== '=') pair
         in (decode name, decode (ByteString.drop 1 value))
    decode = urlDecode True
