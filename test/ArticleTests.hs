{- |
Module      : ArticleTests
Description : Titles, tags, and edits of articles

"WebUrlTests" tests the title that a URL gives.
-}
module ArticleTests (articleTests) where

import Assertions (gives, valid)
import Characters
import Data.Either (isLeft, isRight)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), fromGregorian)
import Eselsohr.Article
import Eselsohr.Id (ArticleId, parseArticleId)
import Eselsohr.WebUrl (parseWebUrl, renderWebUrl)
import Test.Tasty (TestTree, localOption, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, QuickCheckTests (..), checkCoverage, chooseInt, conjoin, cover, elements, forAll, frequency, testProperty, vectorOf, (===))

articleTests :: TestTree
articleTests = localOption (QuickCheckTests 500) $ testGroup "Article" [titleTests, tagTests, editTests]

------------------------------------------------------------------------
-- Titles
------------------------------------------------------------------------

titleTests :: TestTree
titleTests =
    testGroup
        "Titles"
        [ testCase "whitespace is removed at both ends, and becomes one space elsewhere" $ do
            normalized `gives` [("  a" <> Text.singleton space <> "b  ", Right "a b") | space <- whitespace]
            normalized " \ta\n\r  b \x85\x2028 c\x2029 " @?= Right "a b c"
        , testCase "a title shows at least one character" $ do
            normalized `gives` [(text, Left EmptyTitle) | text <- ["", "\x200b \x3164", " \x2060\n", Text.pack whitespace, Text.pack invisible] <> map Text.singleton invisible]
            normalized `gives` [(text, Right text) | text <- "E\x301\x200b" : map (Text.snoc "a") invisible]
        , testCase "control characters are rejected" $
            normalized `gives` [("a" <> Text.singleton control <> "b", Left InvalidTitleCharacter) | control <- controls]
        , testCase "a title has at most 500 characters, and the text for it at most 4,096" $ do
            normalized
                `gives` [ (Text.replicate 500 "😀", Right (Text.replicate 500 "😀"))
                        , (Text.replicate 501 "😀", Left TitleTooLong)
                        , (Text.replicate 3596 " " <> Text.replicate 500 "a", Right (Text.replicate 500 "a"))
                        , (Text.replicate 4097 " ", Left TitleInputTooLong)
                        ]
        , testProperty "a title is read back unchanged" . checkCoverage . forAll genTitleText $ \input ->
            let result = normalized input
             in cover 5 (isLeft result) "rejected" . cover 50 (isRight result) "accepted" $ (result >>= normalized) === result
        ]
  where
    normalized = fmap renderTitle . mkTitle

genTitleText :: Gen Text
genTitleText = do
    -- Control characters are rare, because one of them rejects the whole title.
    count <- frequency [(4, chooseInt (1, 20)), (1, chooseInt (400, 900))]
    Text.pack <$> vectorOf count (frequency [(500, elements "a字😀"), (500, elements (whitespace <> invisible)), (1, elements controls)])

------------------------------------------------------------------------
-- Tags
------------------------------------------------------------------------

tagTests :: TestTree
tagTests =
    testGroup
        "Tags"
        [ testCase "commas separate tags, which are normalized like titles, in lower case, and in alphabetical order" $ do
            rendered
                `gives` [ ("Security,  functional  programming,,security", Right "functional programming, security")
                        , ("b,a , B", Right "a, b")
                        , ("Über, STRAẞE, Σ", Right "straße, über, σ")
                        ]
            parseTags `gives` [(input, Right noTags) | input <- ["", " ", ",", " ,\t, \n", "\x200b,\x3164"]]
        , testCase "a single tag contains no comma" $
            (fmap renderTag . mkTag) `gives` [("  Functional \t Programming ", Right "functional programming"), (" ", Left EmptyTag), ("one, two", Left InvalidTag)]
        , testCase "a tag has at most 50 characters in lower case" $
            -- In lower case, “İ” becomes two characters.
            (fmap renderTag . mkTag)
                `gives` [ (Text.replicate 50 "😀", Right (Text.replicate 50 "😀"))
                        , (Text.replicate 51 "😀", Left InvalidTag)
                        , (Text.replicate 25 "İ", Right (Text.replicate 25 "i\x307"))
                        , (Text.replicate 26 "İ", Left InvalidTag)
                        ]
        , testCase "one invalid tag rejects the whole text" $
            rendered `gives` [(input, Left InvalidTag) | input <- ["good, a\0b", "good, a\x85\&b\x7f", "good, " <> Text.replicate 51 "a"]]
        , testCase "there are at most 10 different tags, and the text for them has at most 4,096 characters" $ do
            let numbers count = Text.intercalate "," (map Text.show [1 .. count :: Int])
            (length . tagList <$> parseTags (numbers 10 <> ",1,2,3")) @?= Right 10
            rendered (numbers 11) @?= Left TooManyTags
            rendered (Text.replicate 4095 "," <> "a") @?= Right "a"
            rendered (Text.replicate 4096 "," <> "a") @?= Left TagInputTooLong
        , testProperty "tags are read back unchanged, together and one by one" . checkCoverage . forAll genTagsText $ \input ->
            let result = parseTags input
                tags = foldMap tagList result
             in cover 5 (isLeft result) "rejected" . cover 40 (length tags > 1) "several tags" $
                    conjoin [(result >>= parseTags . renderTags) === result, map (mkTag . renderTag) tags === map Right tags]
        , testCase "a tag in lower case keeps its form, whatever its letters were" $ do
            let tags = [tag | letter <- map Text.singleton [minBound .. maxBound], Text.toLower letter /= letter, Right tag <- [mkTag letter]]
            assertBool "there are no such letters" (length tags > 1000)
            (mkTag . renderTag) `gives` [(tag, Right tag) | tag <- tags]
        ]
  where
    rendered = fmap renderTags . parseTags

genTagsText :: Gen Text
genTagsText = do
    count <- chooseInt (0, 13)
    separator <- elements [",", ", ", " , ", ",,"]
    Text.intercalate separator <$> vectorOf count tag
  where
    tag = do
        size <- frequency [(20, chooseInt (1, 8)), (1, pure 60)]
        Text.concat <$> vectorOf size (elements ["a", "B", "Ä", "ß", "İ", "Σ", "字", "😀", " "])

------------------------------------------------------------------------
-- Edits
------------------------------------------------------------------------

editTests :: TestTree
editTests =
    testGroup
        "Edits"
        [ testCase "a new article is unread and has no tags" $
            fields (newArticle (articleId article) (articleTitle article) (articleUrl article) (articleCreatedAt article)) @?= fields article{articleState = Unread, articleTags = noTags}
        , testCase "each edit replaces only its own field" $ do
            let title = valid (mkTitle "New title")
                tags = valid (parseTags "new, tags")
            fields (applyChange (NewTitle title) article) @?= fields article{articleTitle = title}
            fields (applyChange (NewTags tags) article) @?= fields article{articleTags = tags}
            for_ [(before, after) | before <- [Unread, Read], after <- [Unread, Read]] $ \(before, after) ->
                fields (applyChange (NewReadState after) article{articleState = before}) @?= fields article{articleState = after}
        ]
  where
    article =
        Article
            { articleId = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174002")
            , articleTitle = valid (mkTitle "Title")
            , articleUrl = valid (parseWebUrl "https://example.com/")
            , articleTags = valid (parseTags "old")
            , articleState = Read
            , articleCreatedAt = UTCTime (fromGregorian 2026 10 4) 0
            }

-- An Article has no Show, because it contains a URL.
fields :: Article -> (ArticleId, Title, Text, Tags, ArticleState, UTCTime)
fields article = (articleId article, articleTitle article, renderWebUrl (articleUrl article), articleTags article, articleState article, articleCreatedAt article)
