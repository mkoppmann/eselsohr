{- |
Module      : ArticleForms
Description : The forms at an article, as a browser submits them and as the page shows them

A form names an article and the revision that it had when the page was loaded.
The tests write the revision as text, because some send one that no page contains.
-}
module ArticleForms
    ( -- * Submitted fields
      edition
    , edit
    , editTags
    , editBoth
    , mark

      -- * Shown forms
    , formOf
    , fieldsOf
    , editField
    , assertForm
    , assertState
    , assertProblems
    , articleTitles
    , shownTags
    ) where

import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (Article (..))
import GHC.Stack (HasCallStack)
import Holders
import Markup
import Test.Tasty.HUnit (Assertion, (@?=))
import WebFixtures (Exchange, anchorOf)

edition :: Article -> Text -> Text
edition target revision = identifierOf target <> "." <> revision

edit, editTags :: Article -> Text -> Text -> [(Text, Text)]
edit target revision title = [("edition", edition target revision), ("title", title)]
editTags target revision tags = [("edition", edition target revision), ("tags", tags)]

editBoth :: Article -> Text -> Text -> Text -> [(Text, Text)]
editBoth target revision title tags = edit target revision title <> [("tags", tags)]

-- | The button that marks an article as @read@ or @unread@.
mark :: Article -> Text -> Text -> [(Text, Text)]
mark target revision state = [(state, edition target revision)]

-- | The form of this kind at the article, which is @edit@, @state@, or @delete@.
formOf :: Text -> Exchange -> Article -> [Node]
formOf kind response target = [form | form <- elements ["form"] (pageOf response), attribute "class" form == Just kind, any ((identifierOf target `Text.isPrefixOf`) . snd) (fieldsOf [form])]

-- | The names and values that a form can submit.
fieldsOf :: [Node] -> [(Text, Text)]
fieldsOf form = [(name, value) | field <- elements ["input", "button"] form, Just name <- [attribute "name" field], Just value <- [attribute "value" field]]

-- | What a field of the form for the title and the tags contains, if the page has it.
editField :: Text -> Exchange -> Article -> Maybe Text
editField name response = lookup name . fieldsOf . formOf "edit" response

assertForm :: (HasCallStack) => Exchange -> Article -> Text -> Text -> Assertion
assertForm response target revision title =
    [(attribute "method" form, lookup "edition" (fieldsOf [form]), lookup "title" (fieldsOf [form])) | form <- formOf "edit" response target]
        @?= [(Just "post", Just (edition target revision), Just title)]

-- | The only button of the form for the read state submits this state and has this label.
assertState :: (HasCallStack) => Exchange -> Article -> Text -> Text -> Text -> Assertion
assertState response target revision state label =
    [(attribute "method" form, fieldsOf [form], contents ["button"] [form]) | form <- formOf "state" response target]
        @?= [(Just "post", mark target revision state, [label])]

-- | The page only shows problems at this article, which begin with these texts.
assertProblems :: (HasCallStack) => Exchange -> Article -> [Text] -> Assertion
assertProblems response target problems = zipWith (fmap . Text.take . Text.length) (problems <> repeat "") shown @?= map (Just (anchorOf (articleId target)),) problems
  where
    shown = [(attribute "id" item, content problem) | (problem, around) <- elementsIn ["p", "div"] (pageOf response), attribute "class" problem == Just "error", item <- take 1 (filter ((/= Nothing) . attribute "id") around)]

-- | The titles of the listed articles.
articleTitles :: Exchange -> [Text]
articleTitles response = contents ["a"] (elements ["li"] (pageOf response))

shownTags :: Exchange -> [Text]
shownTags = contents ["bdi"] . pageOf
