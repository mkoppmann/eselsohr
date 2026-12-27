{- |
Module      : Eselsohr.Web.Form
Description : Decoding and validating the submitted forms

The decoders read an @application/x-www-form-urlencoded@ body, in which only @&@ separates fields, and ignore unknown fields, such as @_method@ or @goto@.
They return 'Nothing' for a field that isn’t UTF-8 text and for a malformed value, except for a URL, a title, or tags, which the validation reports, so that the form can show them again.
-}
module Eselsohr.Web.Form
    ( -- * Adding articles
      AddInput (..)
    , TitleRule (..)
    , AddField (..)
    , AddProblem (..)
    , decodeAddForm
    , validateAdd

      -- * Editing articles
    , renderEdition
    , EditInput (..)
    , EditField (..)
    , decodeEditForm
    , submittedText
    , validateEdit
    , StateInput (..)
    , decodeStateForm
    , RejectedEdit (..)
    , EditProblem (..)
    , rejectedArticle

      -- * Deleting articles and collections
    , decodeDeleteForm
    , decodeConfirmation

      -- * Issuing links
    , decodeLinkForm
    , permissionName
    , scopeName
    , LinkProblem (..)

      -- * Revoking and opening links
    , decodeRevokeForm
    , decodeOpeningForm
    ) where

import Control.Monad (guard)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Either (isLeft, lefts)
import Data.Foldable (toList)
import Data.Functor ((<&>))
import Data.List (find)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Data.Text.Read (decimal)
import Eselsohr.Article (ArticleState (..), Change (..), Title, TitleError (..), mkTitle, parseTags)
import Eselsohr.Capability (Permission (..))
import Eselsohr.Id (ArticleId, CapabilityId, parseArticleId, parseCapabilityId, renderArticleId)
import Eselsohr.Link (AdditionLimit, Lifetime, LinkName, LinkNameError (..), LinkRequest (..), LinkScope (..), OpeningValue, mkAdditionLimit, mkLifetime, mkLinkName, parseOpeningValue)
import Eselsohr.Store (Revision (..))
import Eselsohr.WebUrl (WebUrl, parseWebUrl)
import Network.HTTP.Types (SimpleQuery, urlDecode)

------------------------------------------------------------------------
-- Adding articles
------------------------------------------------------------------------

-- | The submitted texts of a new article, of which a missing one counts as empty.
data AddInput = AddInput
    { inputUrl :: Text
    , inputTitle :: Text
    }
    deriving stock (Eq, Show)

-- | Whether the title of a new article may stay empty, because the server can look for one.
data TitleRule = TitleRequired | TitleOptional
    deriving stock (Eq, Show)

data AddField = UrlEntry | TitleEntry
    deriving stock (Eq, Show)

-- | Why nothing was added: these entries are not valid, or the collection or the link doesn’t take the article.
data AddProblem = InvalidEntries [AddField] | StoredUrl | FullCollection | UsedUpLink
    deriving stock (Eq, Show)

decodeAddForm :: ByteString -> Maybe AddInput
decodeAddForm body = AddInput <$> textField "url" body <*> textField "title" body

-- | The valid URL with the entered title, or with the given source of titles if there is one and no title was entered.
validateAdd :: Maybe source -> AddInput -> Either [AddField] (WebUrl, Either source Title)
validateAdd titles (AddInput url title) = case (parseWebUrl (Text.strip url), chosen) of
    (Right validUrl, Right validTitle) -> Right (validUrl, validTitle)
    (urlResult, titleResult) -> Left ([UrlEntry | isLeft urlResult] <> [TitleEntry | isLeft titleResult])
  where
    chosen = case (mkTitle title, titles) of
        (Left EmptyTitle, Just source) -> Right (Left source)
        (entered, _) -> Right <$> entered

------------------------------------------------------------------------
-- Editing articles
------------------------------------------------------------------------

{- | An article and the revision at which the holder sees it.
Buttons send both as one value, because every article repeats its buttons, and hidden fields would make the page larger.
-}
renderEdition :: ArticleId -> Revision -> Text
renderEdition article (Revision number) = renderArticleId article <> "." <> Text.show number

parseEdition :: Text -> Maybe (ArticleId, Revision)
parseEdition text = case Text.splitOn "." text of
    [article, number] -> (,) <$> either (const Nothing) Just (parseArticleId article) <*> (Revision <$> parseNumber number)
    _ -> Nothing

data EditField = TitleField | TagsField
    deriving stock (Eq, Show)

-- | The submitted texts for an article that the holder saw at a revision, at most one for each field.
data EditInput = EditInput
    { editedArticle :: ArticleId
    , editedRevision :: Revision
    , editedTexts :: NonEmpty (EditField, Text)
    }
    deriving stock (Eq, Show)

{- | The edition and the submitted texts, of which an edit has at least one.
A holder sees only the fields that it may change, so a missing one changes nothing, whereas empty tags remove all.
-}
decodeEditForm :: ByteString -> Maybe EditInput
decodeEditForm body = do
    (article, revision) <- singleField "edition" body >>= parseEdition
    title <- textFields "title" body
    tags <- textFields "tags" body
    guard (length title <= 1 && length tags <= 1)
    EditInput article revision <$> nonEmpty (map (TitleField,) title <> map (TagsField,) tags)

submittedText :: EditField -> EditInput -> Maybe Text
submittedText field = lookup field . toList . editedTexts

validateEdit :: EditInput -> Either [EditField] (NonEmpty Change)
validateEdit input = first (const (lefts (toList checked))) (sequence checked)
  where
    checked = editedTexts input <&> \(field, text) -> first (const field) (validated field text)
    validated = \case
        TitleField -> fmap NewTitle . first (const ()) . mkTitle
        TagsField -> fmap NewTags . first (const ()) . parseTags

data StateInput = StateInput
    { stateArticle :: ArticleId
    , stateRevision :: Revision
    , stateChosen :: ArticleState
    }
    deriving stock (Eq, Show)

-- | The name of the only field with an edition is the new state.
decodeStateForm :: ByteString -> Maybe StateInput
decodeStateForm body = do
    read' <- textFields "read" body
    unread <- textFields "unread" body
    case map (Read,) read' <> map (Unread,) unread of
        [(state, edition)] -> (\(article, revision) -> StateInput article revision state) <$> parseEdition edition
        _ -> Nothing

-- | An edit that was not applied; a submitted read state is always valid, so it can only be stale.
data RejectedEdit = RejectedInput EditInput EditProblem | StaleState ArticleId
    deriving stock (Eq, Show)

-- | These fields are not valid, or the article changed or disappeared after the holder saw it.
data EditProblem = InvalidFields [EditField] | StaleInput
    deriving stock (Eq, Show)

rejectedArticle :: RejectedEdit -> ArticleId
rejectedArticle = \case
    RejectedInput input _ -> editedArticle input
    StaleState article -> article

------------------------------------------------------------------------
-- Deleting articles and collections
------------------------------------------------------------------------

-- | The article to delete, without a revision, because a deletion applies to any.
decodeDeleteForm :: ByteString -> Maybe ArticleId
decodeDeleteForm = articleField

-- | Whether the holder confirmed the deletion of the collection.
decodeConfirmation :: ByteString -> Maybe Bool
decodeConfirmation = checkedField "confirm"

------------------------------------------------------------------------
-- Issuing links
------------------------------------------------------------------------

{- | The request for a link, in which one field can name several permissions, because one checkbox can stand for several.
The scope and the lifetime have to be there exactly once, because a default, or the first of two values, could give the link more than the holder chose.
For the same reason, a malformed or repeated choice of a one-time link or of a limit of additions isn’t ignored.
-}
decodeLinkForm :: ByteString -> Maybe LinkRequest
decodeLinkForm body = do
    permissions <- textFields "permission" body >>= traverse parsePermission . concatMap (Text.splitOn " ")
    scope <- singleField "scope" body >>= parseScope
    lifetime <- singleField "days" body >>= parseLifetime
    name <- textFields "name" body >>= parseName
    oneTime <- checkedField "one-time" body
    additions <- textFields "additions" body >>= parseAdditionLimit
    pure (LinkRequest (Set.fromList permissions) scope lifetime name oneTime additions)

permissionName :: Permission -> Text
permissionName = \case
    ReadArticles -> "read"
    AddArticles -> "add"
    ChangeTitles -> "title"
    ChangeTags -> "tags"
    ChangeReadState -> "state"
    DeleteArticles -> "delete"
    Delegate -> "delegate"
    InspectLinks -> "inspect"
    RevokeLinks -> "revoke"

parsePermission :: Text -> Maybe Permission
parsePermission name = find ((== name) . permissionName) [minBound .. maxBound]

scopeName :: LinkScope -> Text
scopeName = \case
    LinkToCollection -> "collection"
    LinkToArticle identifier -> renderArticleId identifier

parseScope :: Text -> Maybe LinkScope
parseScope = \case
    "collection" -> Just LinkToCollection
    identifier -> either (const Nothing) (Just . LinkToArticle) (parseArticleId identifier)

parseLifetime :: Text -> Maybe Lifetime
parseLifetime text = parseNumber text >>= either (const Nothing) Just . mkLifetime

-- | The name, or 'Nothing' inside if it is missing or blank.
parseName :: [Text] -> Maybe (Maybe LinkName)
parseName = \case
    [] -> Just Nothing
    [value] -> case mkLinkName value of
        Right name -> Just (Just name)
        Left EmptyLinkName -> Just Nothing
        Left InvalidLinkName -> Nothing
    _ -> Nothing

-- | The limit of additions, or 'Nothing' inside if it is missing or empty.
parseAdditionLimit :: [Text] -> Maybe (Maybe AdditionLimit)
parseAdditionLimit = \case
    [] -> Just Nothing
    [""] -> Just Nothing
    [value] -> parseNumber value >>= either (const Nothing) (Just . Just) . mkAdditionLimit
    _ -> Nothing

-- | Why a permitted request created no link: its article is gone, or the collection has as many links as the holder may fill it up to.
data LinkProblem = LinkArticleGone | NoPlaceForLink
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- Revoking and opening links
------------------------------------------------------------------------

decodeRevokeForm :: ByteString -> Maybe CapabilityId
decodeRevokeForm body = singleField "link" body >>= either (const Nothing) Just . parseCapabilityId

decodeOpeningForm :: ByteString -> Maybe OpeningValue
decodeOpeningForm body = singleField "opening" body >>= either (const Nothing) Just . parseOpeningValue

------------------------------------------------------------------------
-- Fields
------------------------------------------------------------------------

articleField :: ByteString -> Maybe ArticleId
articleField body = textField "article" body >>= either (const Nothing) Just . parseArticleId

-- | A number in decimal digits; the limit of its length bounds the parsing and admits every stored revision.
parseNumber :: Text -> Maybe Integer
parseNumber text
    | Text.compareLength text 19 == GT = Nothing
    | Right (number, "") <- decimal text = Just number
    | otherwise = Nothing

-- | Whether a checkbox of this name with the value @yes@ is checked, or 'Nothing' for another value or several.
checkedField :: ByteString -> ByteString -> Maybe Bool
checkedField name body = case [value | (found, value) <- formFields body, found == name] of
    [] -> Just False
    ["yes"] -> Just True
    _ -> Nothing

-- | The first field of this name, empty when it is missing, or 'Nothing' when it isn’t UTF-8 text.
textField :: ByteString -> ByteString -> Maybe Text
textField name = maybe (Just "") (either (const Nothing) Just . decodeUtf8') . lookup name . formFields

-- | The only field of this name, or 'Nothing' when there is none, several, or one that isn’t UTF-8 text.
singleField :: ByteString -> ByteString -> Maybe Text
singleField name body =
    textFields name body >>= \case
        [value] -> Just value
        _ -> Nothing

-- | All fields of this name, or 'Nothing' when one isn’t UTF-8 text.
textFields :: ByteString -> ByteString -> Maybe [Text]
textFields name body = traverse (either (const Nothing) Just . decodeUtf8') [value | (found, value) <- formFields body, found == name]

{- | The decoded names and values; 'Network.HTTP.Types.parseSimpleQuery' would also split the body at semicolons.
Each lookup reads the body again, because the list of a body with many short fields takes far more memory than the body, and anyone can send one without a valid bearer.
-}
formFields :: ByteString -> SimpleQuery
formFields = map field . Char8.split '&'
  where
    field pair =
        let (name, value) = Char8.break (== '=') pair
         in (decode name, decode (ByteString.drop 1 value))
    decode = urlDecode True
