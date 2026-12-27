{- |
Module      : FormTests
Description : Tests of decoding and validating the submitted forms

They name the bodies that a decoder refuses, because a holder could otherwise get a link or an edit that nobody chose.
-}
module FormTests (formTests) where

import Assertions (gives, valid)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (ArticleState (..), Change (..), mkTitle, parseTags, renderTitle)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Id (ArticleId, parseArticleId)
import Eselsohr.Link (LinkRequest (..), mkAdditionLimit, mkLifetime, renderLinkName)
import Eselsohr.Store (Revision (..))
import Eselsohr.Web.Form
import GHC.Stack (HasCallStack)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))

formTests :: TestTree
formTests = testGroup "Forms" [additionTests, editTests, deletionTests, linkTests]

additionTests :: TestTree
additionTests =
    testGroup
        "Adding an article"
        [ testCase "a missing field is empty, other fields are ignored, and only ampersands separate them" $
            decodeAddForm
                `gives` [ ("url=https%3A%2F%2Fexample.com%2F&title=A+title&_method=DELETE&goto=https%3A%2F%2Fevil.example", Just (AddInput "https://example.com/" "A title"))
                        , ("title=Only", Just (AddInput "" "Only"))
                        , ("url=https://example.com/a;b?c=d&title=One;+two", Just (AddInput "https://example.com/a;b?c=d" "One; two"))
                        , ("url=a%26b&title=c%3Bd", Just (AddInput "a&b" "c;d"))
                        , ("url=%FF&title=x", Nothing)
                        ]
        , testCase "the validation trims the URL, and names each field that is not valid" $ do
            validated Nothing `gives` always
            validated (Just "source") `gives` always
        , testCase "an empty title is valid if the server can look for one" $ do
            validated Nothing `gives` [(("https://example.com/", empty), Left [TitleEntry]) | empty <- emptyTitles]
            validated (Just "source") `gives` [(("https://example.com/", empty), Right (Left "source")) | empty <- emptyTitles]
            validated Nothing ("", "") @?= Left [UrlEntry, TitleEntry]
            validated (Just "source") ("", "") @?= Left [UrlEntry]
        ]
  where
    validated :: Maybe Text -> (Text, Text) -> Either [AddField] (Either Text Text)
    validated titles (url, title) = fmap renderTitle . snd <$> validateAdd titles (AddInput url title)
    always =
        [ ((" https://example.com/ ", " A  title"), Right (Right "A title"))
        , (("ftp://example.com/", "A title"), Left [UrlEntry])
        , (("https://example.com/", tooLong), Left [TitleEntry])
        , (("", tooLong), Left [UrlEntry, TitleEntry])
        ]
    tooLong = Text.replicate 501 "a"
    emptyTitles = ["", " \n", "\x200b\x3164"]

editTests :: TestTree
editTests =
    testGroup
        "Editing an article"
        [ testCase "an edit has one article and revision, and a title, tags, or both, which can be any text" $ do
            let decoded number = Just . EditInput article (Revision number)
            decodeEditForm
                `gives` [ (edition <> ".0&title=+A+title+&_method=DELETE", decoded 0 ((TitleField, " A title ") :| []))
                        , (edition <> ".7&tags=", decoded 7 ((TagsField, "") :| []))
                        , (edition <> ".9223372036854775808&tags=+One%2C,two&title=", decoded 9223372036854775808 ((TitleField, "") :| [(TagsField, " One,,two")]))
                        ]
            decodeEditForm `refuses` ["title=x", "article=" <> identifier <> "&title=x"]
            decodeEditForm `refuses` map ((edition <> ".0") <>) ["", "&title=%FF", "&title=x&tags=%FF", "&title=x&title=x", "&tags=&tags=", "&title=x&tags=&tags=a", "&title=x&" <> edition <> ".0"]
            decodeEditForm `refuses` map ("title=x&edition" <>) malformedEditions
        , testCase "an edit is valid if each of its values is, and otherwise names those that are not" $
            (validateEdit . EditInput article (Revision 0))
                `gives` [ ((TitleField, " New ") :| [], Right (title :| []))
                        , ((TagsField, "B,a") :| [], Right (tags :| []))
                        , ((TitleField, "New") :| [(TagsField, "a,b")], Right (title :| [tags]))
                        , ((TitleField, "") :| [(TagsField, "")], Left [TitleField])
                        , ((TitleField, "New") :| [(TagsField, "\0")], Left [TagsField])
                        , ((TitleField, "") :| [(TagsField, "\0")], Left [TitleField, TagsField])
                        ]
        , testCase "a change of the read state has exactly one of the two states" $ do
            let version = "=" <> identifier <> ".7"
            decodeStateForm
                `gives` [ ("_method=DELETE&read" <> version, Just (StateInput article (Revision 7) Read))
                        , ("_method=DELETE&unread" <> version, Just (StateInput article (Revision 7) Unread))
                        ]
            decodeStateForm `refuses` [name <> value | name <- ["read", "unread"], value <- malformedEditions]
            decodeStateForm `refuses` ["", "state" <> version, "Read" <> version, "read+" <> version, "read" <> version <> "&unread" <> version, "read" <> version <> "&read" <> version, "read" <> version <> "&unread=%FF"]
        ]
  where
    identifier = "123e4567-e89b-42d3-a456-426614174002"
    edition = "edition=" <> identifier
    title = NewTitle (valid (mkTitle "New"))
    tags = NewTags (valid (parseTags "a, b"))
    -- What follows the name of a field whose value is no edition.
    malformedEditions =
        ["", "=", "=%FF", "=x.0", "=123E4567-e89b-42d3-a456-426614174002.0", "=123e4567-e89b-42d3-a456-426614174002", "=123e4567-e89b-42d3-a456-426614174002.0.0"]
            <> map ("=123e4567-e89b-42d3-a456-426614174002." <>) ["", "-1", "%2B1", "1x", "1.0", "10000000000000000000", "%FF"]

deletionTests :: TestTree
deletionTests =
    testCase "deleting an article needs only its identifier" $ do
        decodeDeleteForm
            `gives` [ (field <> "&edition=x&_method=PUT", Just article)
                    , (field <> "&article=123e4567-e89b-42d3-a456-426614174003", Just article)
                    ]
        decodeDeleteForm `refuses` ["", "edition=123e4567-e89b-42d3-a456-426614174002.0", "article=", "article=x", "article=%FF"]
  where
    field = "article=123e4567-e89b-42d3-a456-426614174002"

linkTests :: TestTree
linkTests =
    testGroup
        "Issuing a link"
        [ testCase "a field can have one permission or several" $ do
            requested requestedPermissions
                `gives` [ ("", Just Set.empty)
                        , ("&permissions=read", Just Set.empty)
                        , ("&permission=read&permission=read", Just (Set.singleton ReadArticles))
                        , (foldMap ("&permission=" <>) names, Just (Set.fromList [minBound .. maxBound]))
                        , ("&permission=read+title&permission=delegate%20inspect+revoke", Just (Set.fromList [ReadArticles, ChangeTitles, Delegate, InspectLinks, RevokeLinks]))
                        ]
                    <> [("&permission=" <> name, Just (Set.singleton permission)) | (name, permission) <- zip names [minBound .. maxBound]]
            (decodeLinkForm . (required <>) . ("&permission=" <>))
                `refuses` ["", "+", "+read", "read+", "read++add", "read,add", "read%09add", "read+owner", "Read", "%FF"]
        , testCase "the scope and the days are there exactly once" $ do
            (fmap requestedScope . decodeLinkForm)
                `gives` [ ("scope=collection&days=7&_method=GET", Just WholeCollection)
                        , ("days=7&scope=123e4567-e89b-42d3-a456-426614174002", Just (OneArticle article))
                        ]
            (fmap requestedLifetime . decodeLinkForm . ("scope=collection&days=" <>))
                `gives` [("1", lifetime 1), ("36500", lifetime 36500), ("0", Nothing), ("36501", Nothing), ("%2B7", Nothing), ("", Nothing)]
            decodeLinkForm `refuses` ["", "scope=collection", "days=7", "scope=collection&scope=collection&days=7", "scope=collection&days=7&days=7", "scope=&days=7", "scope=%FF&days=7"]
        , testCase "a name can be missing or blank, but not malformed or repeated" $
            requested (fmap renderLinkName . requestedName)
                `gives` [(blank, Just Nothing) | blank <- ["", "&name=", "&name=+%09+", "&name=%C2%85%E2%80%8B"]]
                    <> [("&name=+Book++club+", Just (Just "Book club")), ("&name=" <> Char8.replicate 100 'a', Just (Just (Text.replicate 100 "a")))]
                    <> [(refused, Nothing) | refused <- ["&name=%FF", "&name=a%00", "&name=" <> Char8.replicate 101 'a', "&name=a&name=a", "&name=&name=a"]]
        , testCase "the choice of a one-time link can be missing, but not malformed or repeated" $
            requested requestedOneTime
                `gives` [("", Just False), ("&one_time=yes&One-time=yes", Just False), ("&one-time=yes", Just True)]
                    <> [(refused, Nothing) | refused <- ["&one-time", "&one-time=", "&one-time=no", "&one-time=Yes", "&one-time=yes+", "&one-time=%FF", "&one-time=yes&one-time=yes", "&one-time=yes&one-time="]]
        , testCase "a limit of additions can be missing or empty, but not malformed or repeated" $
            requested requestedAdditions
                `gives` [(unlimited, Just Nothing) | unlimited <- ["", "&additions=", "&Additions=0"]]
                    <> [("&additions=1", Just (limit 1)), ("&additions=1000", Just (limit 1000))]
                    <> [("&additions=" <> refused, Nothing) | refused <- ["0", "1001", "-1", "+1", "1+", "%2B1", "1.0", "1e2", "x", "%FF", Char8.replicate 20 '1', "1&additions=1", "&additions=1"]]
        ]
  where
    required = "scope=collection&days=7"
    requested :: (LinkRequest -> a) -> ByteString -> Maybe a
    requested field = fmap field . decodeLinkForm . (required <>)
    names = ["read", "add", "title", "tags", "state", "delete", "delegate", "inspect", "revoke"]
    lifetime = either (const Nothing) Just . mkLifetime
    limit = Just . valid . mkAdditionLimit

-- | The decoder refuses each of these bodies. A failure shows those that it reads.
refuses :: (HasCallStack) => (ByteString -> Maybe a) -> [ByteString] -> Assertion
refuses decoder bodies = [body | body <- bodies, isJust (decoder body)] @?= []

article :: ArticleId
article = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174002")
