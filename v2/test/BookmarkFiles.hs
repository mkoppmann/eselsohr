{- |
Module      : BookmarkFiles
Description : Tests of the file with the bookmarks of an export

One test shows a whole file, and a property reads generated files again, with a reader that knows nothing but the form of a bookmark.
A text that is not escaped would end its attribute or its element early, so the reader would find another bookmark or none.
What browsers and bookmark managers make of such a file was only tried by hand.
-}
module BookmarkFiles (bookmarkFileTests) where

import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as Lazy
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, diffUTCTime, fromGregorian)
import Eselsohr.Article
import Eselsohr.BookmarkFile (renderBookmarkFile)
import Eselsohr.Id (parseArticleId)
import Eselsohr.WebUrl (parseWebUrl, renderWebUrl)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, chooseInteger, elements, forAllBlind, listOf, suchThatMap, testProperty, (===))

bookmarkFileTests :: TestTree
bookmarkFileTests =
    testGroup
        "Bookmark file"
        [ testCase "the unread and the read articles are in two folders, in their order" $ do
            let articles =
                    [ article "https://example.com/?a=1&b='2'" "Fish & <b>\"Chips\"</b>" "c++, food & drink" Unread 1766600000.9
                    , article "https://example.com/read" "Größe" "" Read 0
                    , article "https://example.com/unread" "It’s 日本語" "books" Unread (-0.5)
                    ]
            rendered articles
                @?= document
                    [ "<DT><H3>Unread</H3>"
                    , "<DL><p>"
                    , "<DT><A HREF=\"https://example.com/?a=1&amp;b=&#39;2&#39;\" ADD_DATE=\"1766600000\" TOREAD=\"1\" TAGS=\"c++,food &amp; drink\">Fish &amp; &lt;b&gt;&quot;Chips&quot;&lt;/b&gt;</A>"
                    , "<DT><A HREF=\"https://example.com/unread\" ADD_DATE=\"-1\" TOREAD=\"1\" TAGS=\"books\">It’s 日本語</A>"
                    , "</DL><p>"
                    , "<DT><H3>Read</H3>"
                    , "<DL><p>"
                    , "<DT><A HREF=\"https://example.com/read\" ADD_DATE=\"0\" TOREAD=\"0\">Größe</A>"
                    , "</DL><p>"
                    ]
        , testCase "a folder without articles is left out" $ do
            rendered [] @?= document []
            rendered [article "https://example.com/" "Title" "" Read 0]
                @?= document ["<DT><H3>Read</H3>", "<DL><p>", "<DT><A HREF=\"https://example.com/\" ADD_DATE=\"0\" TOREAD=\"0\">Title</A>", "</DL><p>"]
        , testProperty "every bookmark can be read again, whatever its texts contain" . forAllBlind (listOf genArticle) $ \articles ->
            let written = filter ((== Unread) . articleState) articles <> filter ((== Read) . articleState) articles
             in map readBookmark (filter ("<DT><A" `Text.isPrefixOf`) (Text.lines (rendered articles))) === map (Just . contents) written
        ]

rendered :: [Article] -> Text
rendered = decodeUtf8 . Lazy.toStrict . renderBookmarkFile

document :: [Text] -> Text
document entries =
    Text.unlines $
        [ "<!DOCTYPE NETSCAPE-Bookmark-file-1>"
        , "<META HTTP-EQUIV=\"Content-Type\" CONTENT=\"text/html; charset=UTF-8\">"
        , "<TITLE>Bookmarks</TITLE>"
        , "<H1>Bookmarks</H1>"
        , "<DL><p>"
        ]
            <> entries
            <> ["</DL><p>"]

------------------------------------------------------------------------
-- Reading a bookmark
------------------------------------------------------------------------

-- | The attributes and the title that a bookmark should have.
contents :: Article -> ([(Text, Text)], Text)
contents stored =
    ( [ ("HREF", renderWebUrl (articleUrl stored))
      , ("ADD_DATE", Text.pack (show (floor (articleCreatedAt stored `diffUTCTime` epoch) :: Integer)))
      , ("TOREAD", if articleState stored == Unread then "1" else "0")
      ]
        <> [("TAGS", Text.intercalate "," (map renderTag tags)) | let tags = tagList (articleTags stored), not (null tags)]
    , renderTitle (articleTitle stored)
    )

readBookmark :: Text -> Maybe ([(Text, Text)], Text)
readBookmark line = do
    (attributes, content) <- readAttributes <$> Text.stripPrefix "<DT><A" line
    title <- Text.stripPrefix ">" content >>= Text.stripSuffix "</A>"
    if Text.any (`elem` ['<', '>']) title then Nothing else Just (attributes, unescape title)

readAttributes :: Text -> ([(Text, Text)], Text)
readAttributes input = case Text.stripPrefix " " input of
    Nothing -> ([], input)
    Just attribute ->
        let (name, assigned) = Text.breakOn "=\"" attribute
            (value, rest) = Text.breakOn "\"" (Text.drop 2 assigned)
         in first ((name, unescape value) :) (readAttributes (Text.drop 1 rest))

unescape :: Text -> Text
unescape input = foldl' (\text (escaped, character) -> Text.replace escaped character text) input [("&lt;", "<"), ("&gt;", ">"), ("&quot;", "\""), ("&#39;", "'"), ("&amp;", "&")]

------------------------------------------------------------------------
-- Articles
------------------------------------------------------------------------

article :: Text -> Text -> Text -> ArticleState -> NominalDiffTime -> Article
article url title tags state seconds = Article identifier (valid (mkTitle title)) (valid (parseWebUrl url)) (valid (parseTags tags)) state (addUTCTime seconds epoch)
  where
    identifier = valid (parseArticleId "123e4567-e89b-42d3-a456-426614174002")

valid :: (Show e) => Either e a -> a
valid = either (error . show) id

epoch :: UTCTime
epoch = UTCTime (fromGregorian 1970 1 1) 0

-- | An article whose texts look like markup.
genArticle :: Gen Article
genArticle = do
    title <- genText `suchThatMap` (rightToMaybe . mkTitle)
    tags <- genText `suchThatMap` (rightToMaybe . parseTags)
    url <- (("https://example.com/" <>) <$> genText) `suchThatMap` (rightToMaybe . parseWebUrl)
    state <- elements [Unread, Read]
    microseconds <- chooseInteger (-(10 ^ (17 :: Int)), 10 ^ (17 :: Int))
    pure (Article (articleId fixture) title url tags state (addUTCTime (fromInteger microseconds / 1000000) epoch))
  where
    fixture = article "https://example.com/" "Title" "" Unread 0
    rightToMaybe = either (const Nothing) Just

genText :: Gen Text
genText = Text.concat <$> listOf (elements ["a", "Z", "1", " ", "\n", ",", "&", "<", ">", "\"", "'", ";", "#", "=", "&amp;", "&lt;", "&#39;", "</A>", "<DT>", "\" ADD_DATE=\"0", "ü", "日", "\x202E"])
