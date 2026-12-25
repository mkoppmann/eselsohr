{- |
Module      : Eselsohr.Web.Form
Description : Decoding and validating the submitted forms

The decoders read the fields of an @application/x-www-form-urlencoded@ body.
Only @&@ separates fields, other fields such as @_method@ or @goto@ are ignored, and a field that is not UTF-8 text makes the whole body undecodable.

'decodeAddForm' reads the @url@ and @title@ fields, and a missing one counts as empty.
'validateAdd' checks both values with the domain constructors, after trimming the whitespace around the URL, and reports every field that fails as a t'AddProblem'.
If the caller has another source of titles, a title without a visible character is no problem, and the result contains this source instead of a title.
An t'AddInput' keeps the submitted text and its problems, which also include a URL that the collection already contains and a full collection, so that the add form can show them again; 'emptyAddInput' is the form before any submission.

The button of an edit sends what 'renderEdition' writes, an article with the revision that the page shows, because every article repeats its buttons, and hidden fields would make the page larger.
'decodeEditForm' reads it from the field @edition@, and the new values from @title@ and @tags@.
A holder sees only the fields that it may change, so a missing one changes nothing, whereas an empty @tags@ removes all tags.
'decodeStateForm' reads it from the field @read@ or @unread@, whose name is the new state.
A body without exactly one well-formed edition is undecodable, because the server rendered it, whereas the title and the tags stay the texts that the holder typed.
So is an edit without either of these two, or with one of them repeated, because no form sends it.
'validateEdit' checks the texts with the domain constructors and names each that fails as an t'EditField'.
A t'RejectedEdit' is an edit that was not applied, so that the page can show the reason, and the form the submitted values again.

'decodeDeleteForm' reads only the @article@ field, because a deletion applies to any revision.
'decodeConfirmation' reads whether a submission that deletes the whole collection contains the @confirm@ field of its checkbox.

'decodeLinkForm' reads a request for a link: any number of @permission@ fields, @scope@, which is @collection@ or the identifier of an article, @days@, its lifetime, and @name@, which can be missing or blank.
Each @permission@ field names one or more permissions, separated by single spaces, because one checkbox can stand for several.
Without exactly one valid scope and lifetime the body is undecodable, because a default, or the first of two values, could give the link more than the holder chose.
The same holds for an unknown permission and for an invalid or repeated name, while a request without permissions is a valid choice.
'permissionName' and 'scopeName' are the values that a page writes into such a form.
A t'LinkProblem' is the reason why a permitted request created no link.

'decodeRevokeForm' reads exactly one @link@ field, which names the link to revoke.
-}
module Eselsohr.Web.Form
    ( -- * Adding articles
      AddInput (..)
    , AddProblem (..)
    , emptyAddInput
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

      -- * Revoking links
    , decodeRevokeForm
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
import Eselsohr.Link (Lifetime, LinkName, LinkNameError (..), LinkRequest (..), LinkScope (..), mkLifetime, mkLinkName)
import Eselsohr.Store (Revision (..))
import Eselsohr.WebUrl (WebUrl, parseWebUrl)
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

-- | The valid URL with the entered title, or with the given source of titles if there is one and no title was entered.
validateAdd :: Maybe source -> Text -> Text -> Either [AddProblem] (WebUrl, Either source Title)
validateAdd available url title = case (parseWebUrl (Text.strip url), chosen) of
    (Right validUrl, Right validTitle) -> Right (validUrl, validTitle)
    (urlResult, titleResult) -> Left ([InvalidUrl | isLeft urlResult] <> [InvalidTitle | isLeft titleResult])
  where
    chosen = case (mkTitle title, available) of
        (Left EmptyTitle, Just source) -> Right (Left source)
        (entered, _) -> Right <$> entered

------------------------------------------------------------------------
-- Editing articles
------------------------------------------------------------------------

-- | An article and the revision at which the holder sees it.
renderEdition :: ArticleId -> Revision -> Text
renderEdition article (Revision number) = renderArticleId article <> "." <> Text.show number

parseEdition :: Text -> Maybe (ArticleId, Revision)
parseEdition text = case Text.splitOn "." text of
    [article, number] -> (,) <$> either (const Nothing) Just (parseArticleId article) <*> (Revision <$> parseNumber number)
    _ -> Nothing

-- | What an edit can change by a text.
data EditField = TitleField | TagsField
    deriving stock (Eq, Show)

-- | The submitted texts for an article that the holder saw at a revision, at most one for each field.
data EditInput = EditInput
    { editedArticle :: ArticleId
    , editedRevision :: Revision
    , editedTexts :: NonEmpty (EditField, Text)
    }
    deriving stock (Eq, Show)

-- | The edition and the submitted texts, or 'Nothing' when one is not UTF-8 text or repeated, the edition is missing or malformed, or there is neither a title nor tags.
decodeEditForm :: ByteString -> Maybe EditInput
decodeEditForm body = do
    (article, revision) <- singleField "edition" body >>= parseEdition
    title <- textFields "title" body
    tags <- textFields "tags" body
    guard (length title <= 1 && length tags <= 1)
    EditInput article revision <$> nonEmpty (map (TitleField,) title <> map (TagsField,) tags)

-- | The submitted text of a field, or 'Nothing' if the edit doesn’t name it.
submittedText :: EditField -> EditInput -> Maybe Text
submittedText field = lookup field . toList . editedTexts

-- | The changes of an edit, or the fields that are not valid.
validateEdit :: EditInput -> Either [EditField] (NonEmpty Change)
validateEdit input = first (const (lefts (toList checked))) (sequence checked)
  where
    checked = editedTexts input <&> \(field, text) -> first (const field) (validated field text)
    validated = \case
        TitleField -> fmap NewTitle . first (const ()) . mkTitle
        TagsField -> fmap NewTags . first (const ()) . parseTags

-- | A submitted read state for an article that the holder saw at a revision.
data StateInput = StateInput
    { stateArticle :: ArticleId
    , stateRevision :: Revision
    , stateChosen :: ArticleState
    }
    deriving stock (Eq, Show)

-- | The new state and the edition, or 'Nothing' when the edition is missing, repeated, or malformed.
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

-- | The article to delete, or 'Nothing' when it is malformed.
decodeDeleteForm :: ByteString -> Maybe ArticleId
decodeDeleteForm = articleField

-- | Whether the holder confirmed the deletion of the collection, or 'Nothing' if the field is repeated or has a value that no page contains.
decodeConfirmation :: ByteString -> Maybe Bool
decodeConfirmation body = case [value | ("confirm", value) <- formFields body] of
    [] -> Just False
    ["yes"] -> Just True
    _ -> Nothing

------------------------------------------------------------------------
-- Issuing links
------------------------------------------------------------------------

-- | The permissions, the scope, the lifetime, and the name of a link, or 'Nothing' when one of them is malformed, one of the last three is repeated, or the scope or the lifetime is missing.
decodeLinkForm :: ByteString -> Maybe LinkRequest
decodeLinkForm body = do
    permissions <- textFields "permission" body >>= traverse parsePermission . concatMap (Text.splitOn " ")
    scope <- singleField "scope" body >>= parseScope
    lifetime <- singleField "days" body >>= parseLifetime
    name <- textFields "name" body >>= parseName
    pure (LinkRequest (Set.fromList permissions) scope lifetime name)

-- | The value that stands for a permission in a form.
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

-- | The value that stands for a scope in a form.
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

-- | The name in the values of its field, or 'Nothing' inside if there is none.
parseName :: [Text] -> Maybe (Maybe LinkName)
parseName = \case
    [] -> Just Nothing
    [value] -> case mkLinkName value of
        Right name -> Just (Just name)
        Left EmptyLinkName -> Just Nothing
        Left InvalidLinkName -> Nothing
    _ -> Nothing

-- | The article of the new link is gone, or the collection has as many links as the holder may fill it up to.
data LinkProblem = LinkArticleGone | NoPlaceForLink
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- Revoking links
------------------------------------------------------------------------

-- | The link to revoke, or 'Nothing' when it is missing, repeated, or malformed.
decodeRevokeForm :: ByteString -> Maybe CapabilityId
decodeRevokeForm body = singleField "link" body >>= either (const Nothing) Just . parseCapabilityId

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

-- | The first field of the name in a form body, empty when it is missing, or 'Nothing' when it is not UTF-8 text.
textField :: ByteString -> ByteString -> Maybe Text
textField name = maybe (Just "") (either (const Nothing) Just . decodeUtf8') . lookup name . formFields

-- | The value of the only field of the name in a form body, or 'Nothing' when there is none, several, or one that is not UTF-8 text.
singleField :: ByteString -> ByteString -> Maybe Text
singleField name body =
    textFields name body >>= \case
        [value] -> Just value
        _ -> Nothing

-- | All fields of the name in a form body, or 'Nothing' when one is not UTF-8 text.
textFields :: ByteString -> ByteString -> Maybe [Text]
textFields name body = traverse (either (const Nothing) Just . decodeUtf8') [value | (found, value) <- formFields body, found == name]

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
