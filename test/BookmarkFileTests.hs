{- |
Module      : BookmarkFileTests
Description : Writing and reading the file with bookmarks

A property reads generated files again, with a reader of its own that finds another bookmark or none if a text isn’t escaped.
No test shows what browsers and bookmark managers make of such a file, and the files of these programs are imitated.
-}
module BookmarkFileTests (bookmarkFileTests) where

import Assertions (gives, valid)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as Lazy
import Data.Either (rights)
import Data.Foldable (fold, for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, diffUTCTime, fromGregorian)
import Eselsohr.Article
import Eselsohr.BookmarkFile
import Eselsohr.Id (parseArticleId)
import Eselsohr.WebUrl (parseWebUrl, renderWebUrl)
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, chooseInteger, elements, forAll, forAllBlind, listOf, suchThatMap, testProperty, (===))

bookmarkFileTests :: TestTree
bookmarkFileTests =
    testGroup "Bookmark file" $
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
        , testProperty "an export contains every article for an import" . forAllBlind (listOf genArticle) $ \articles ->
            let written = filter ((== Unread) . articleState) articles <> filter ((== Read) . articleState) articles
             in map snd (found (Lazy.toStrict (renderBookmarkFile articles))) === map (Just . expected) written
        , testCase "the files of other programs are read" $
            found `gives` programs
        , testCase "a bookmark is recognized in each form that HTML allows" $
            for_ forms $ \form ->
                (form, found form) @?= (form, [(1, Just (plain "https://example.com/" "Title"))])
        , testCase "a bookmark without an end tag ends at the next element and loses its title" $
            for_ ["<DT>", "<dd>Text", "<DL><p>", "</DL><p>", "<H3>", "<HR>", "<A HREF='ftp://example.com/'>"] $ \next ->
                (next, take 1 (found ("<A HREF='https://example.com/'>A <b>\n" <> next <> "<A HREF='https://example.com/2'>B</A>")))
                    @?= (next, [(1, Just (Described "https://example.com/" "https://example.com/" "" Unread Nothing [LostTitle]))])
        , testCase "a broken or unusable bookmark is reported with its line, and the others are found" $
            for_ [(text, start) | text <- unusable, start <- ["<DT>", ""]] $ \(text, start) -> do
                let good number = start <> "<A HREF=\"https://example.com/" <> number <> "\">Title</A>\r\n"
                    result number = Just (plain ("https://example.com/" <> number) "Title")
                (text, found (good "1" <> "\n" <> text <> "\r\n" <> good "2")) @?= (text, [(1, result "1"), (3, Nothing), (4, result "2")])
        , testCase "a missing quote hides no other bookmark in its line" $
            for_ ["<A HREF=\"https://example.com/>Title</A>", "<A HREF=\"https://example.com/\" TAGS=\"a>Title</A>"] $ \text ->
                for_ ["", "\n", "<A TITLE=\"\">", "\n<A TITLE=\"\">"] $ \end ->
                    for_ ["\"", "'"] $ \quote ->
                        (text, end, quote, found (text <> "<A HREF=" <> quote <> "https://example.com/2" <> quote <> ">Title</A>" <> end))
                            @?= (text, end, quote, [(1, Nothing), (1, Just (plain "https://example.com/2" "Title"))])
        , testCase "an incomplete bookmark at the end of the file is unusable" $
            for_ ["<A HREF=\"https://example.com/", "<A HREF=\"https://example.com/\"", "<A HREF=\"https://example.com/\">", "<A HREF=\"https://example.com/\">Title</A"] $ \text ->
                (text, found text) @?= (text, [(1, Nothing)])
        , testCase "an unusable bookmark is known by the starts of its title and its address" $
            (\text -> [(renderTitle <$> unusableTitle bookmark, renderTitle <$> unusableAddress bookmark) | Left bookmark <- entries text])
                `gives` [ ("<A HREF=\"javascript:x()\">Gr\xc3\xb6\xc3\x9f\&e &amp; more</A>", [(Just "Größe & more", Just "javascript:x()")])
                        , ("<A HREF=\"" <> Char8.replicate 100 'a' <> "\">" <> Char8.replicate 101 'b' <> "</A>", [(Just (Text.replicate 99 "b" <> "…"), Just (Text.replicate 100 "a"))])
                        , ("<A HREF=\"\xff\">" <> Char8.replicate 1000 ' ' <> "Title</A>", [(Just "Title", Nothing)])
                        , ("<A HREF=\"about:config\"></A>", [(Nothing, Just "about:config")])
                        , ("<A HREF=\"about:config\">Title", [(Nothing, Just "about:config")])
                        , ("<A HREF=\"https://example.com/>Title</A>", [(Nothing, Nothing)])
                        ]
        , testCase "everything else is no bookmark" $
            for_ ["", "<", "<a", "<a>", "<A NAME=\"a\">Title</A>", "<ABBR HREF=\"https://example.com/\">Title</ABBR>", "<\0A\0 \0H\0R\0E\0F\0", "SQLite format 3\0"] $ \text ->
                (text, found text) @?= (text, [])
        , testCase "a title that an article can’t have is shortened, or replaced by the URL" $ do
            let titled title = [(title', losses) | (_, Just (Described _ title' _ _ _ losses)) <- found ("<A HREF=https://example.com/>" <> title <> "</A>")]
            titled
                `gives` ( [ (" \n Fish\t&amp;&nbsp;Chips ", [("Fish & Chips", [])])
                          , (Char8.replicate 500 'a', [(Text.replicate 500 "a", [])])
                          ]
                            <> [(" " <> Char8.replicate size 'a', [(Text.replicate 499 "a" <> "…", [LostTitle])]) | size <- [501, 65000]]
                            <> [(title, [("https://example.com/", [])]) | title <- ["", " \n", "&#8203;"]]
                            <> [(title, [("https://example.com/", [LostTitle])]) | title <- [Char8.replicate 100000 'a', longReference, "a&#7;", "Gr\xfc\xdf\&e"]]
                        )
        , testCase "tags that an article can’t have are left out" $ do
            let tagged tags = [(tags', losses) | (_, Just (Described _ _ tags' _ _ losses)) <- found ("<A HREF=https://example.com/ TAGS=\"" <> tags <> "\">Title</A>")]
                numbered numbers = Char8.intercalate "," (map (Char8.pack . show) numbers)
            tagged
                `gives` [ ("", [("", [])])
                        , ("Food &amp; Drink, books,,&#8203;,BOOKS", [("books, food & drink", [])])
                        , (numbered ([1 .. 9] <> [1 .. 10 :: Int]), [("1, 10, 2, 3, 4, 5, 6, 7, 8, 9", [])])
                        , (numbered [11, 10 .. 1 :: Int], [("10, 11, 2, 3, 4, 5, 6, 7, 8, 9", [LostTags])])
                        , ("a&#7;,books," <> Char8.replicate 51 'a', [("books", [LostTags])])
                        , ("b\xfc\&cher,books", [("", [LostTags])])
                        , (longReference, [("", [LostTags])])
                        ]
        , testCase "only a positive number of seconds is a time" $ do
            let timed time = [time' | (_, Just (Described _ _ _ _ time' _)) <- found ("<A HREF=https://example.com/ ADD_DATE=\"" <> time <> "\">Title</A>")]
            timed `gives` ([("1766600000", [Just 1766600000]), ("1", [Just 1]), ("99999999999", [Just 99999999999])] <> [(time, [Nothing]) | time <- ["", "0", "-1", "100000000000", "1766600000.5", "1766600000000", "2026-12-25", "\xd9\xa1"]])
        , testCase "an article is only read if the file says so" $ do
            let stated value = [state | (_, Just (Described _ _ _ state _ _)) <- found ("<A HREF=https://example.com/ TOREAD=\"" <> value <> "\">Title</A>")]
            stated `gives` [("0", [Read]), ("1", [Unread]), ("", [Unread]), ("yes", [Unread])]
        , testProperty "no text before a bookmark hides it" . forAll ((,) . Char8.concat <$> listOf (elements fragments) <*> elements ["<DT>", ""]) $ \(before, start) ->
            map snd (take 1 (reverse (found (before <> "\n" <> start <> "<A HREF=\"https://example.com/\">Title</A>\n")))) === [Just (plain "https://example.com/" "Title")]
        , testCase "articles have the times of their bookmarks, or else the present, in the order of the file" $ do
            let timed = Char8.unwords . map (\time -> "<A HREF=https://example.com/ ADD_DATE=" <> time <> ">Title</A>")
                bookmarks = rights . entries . timed
                times = map ((`diffUTCTime` epoch) . articleCreatedAt) . bookmarkedArticles (addUTCTime 1000.5 epoch) . map (articleId fixture,) . bookmarks
            times
                `gives` [ ([], [])
                        , (["7"], [7])
                        , (["7", "7", "8", "7"], [7.000003, 7.000002, 8.000001, 7])
                        , (["1000", "0", "1001", ""], [1000.000003, 1000.499999, 1000.499998, 1000.499997])
                        , (["0"], [1000.5])
                        ]
        , testCase "a file of another format, with too many bookmarks, or without one is refused" $ do
            let bookmarks count = named (Char8.concat (replicate count "<A HREF=\"\">"))
            fmap length . readBookmarkFile
                `gives` [ ("", Left OtherFormat)
                        , ("<!DOCTYPE html><A HREF=\"https://example.com/\">Title</A>", Left OtherFormat)
                        , ("\xef\xbb\xbf<!doctype netscape-bookmark-file-2>\n<A HREF=\"\">", Right 1)
                        , (named "<P>Text</P>", Left NoBookmarks)
                        , (bookmarks 20000, Right 20000)
                        , (bookmarks 20001, Left TooManyBookmarks)
                        ]
        ]
            <> [ -- A search that starts again at each of these places would take minutes.
               localOption (mkTimeout 10000000) . testCase ("the time doesn’t grow faster than a file that starts with " <> show start) . for_ (fragments <> glued <> references) $ \part -> do
                let results = readBookmarkFile (named start <> Char8.concat (replicate (1048576 `div` Char8.length part) part))
                assertBool (show part) (length [loss | Right bookmark <- fold results, loss <- bookmarkLosses bookmark] < 100)
                assertBool (show part) (length [name | Left bookmark <- fold results, Just name <- [unusableTitle bookmark, unusableAddress bookmark], renderTitle name /= ""] < 100)
               | start <- ["", "<a ", "<a href='", "<a href=x>"]
               ]
  where
    -- Each of them could be one value up to the end of the file.
    glued = ["<a/x=", "<a/x=y\"", "<a/x=y'"]
    references = ["<a href=https://example.com/ add_date=1" <> digits <> " tags=" <> digits <> ">&#" <> digits <> ";</a>" | digits <- [Char8.replicate 60000 '1']]

rendered :: [Article] -> Text
rendered = decodeUtf8 . Lazy.toStrict . renderBookmarkFile

document :: [Text] -> Text
document listed =
    Text.unlines $
        [ "<!DOCTYPE NETSCAPE-Bookmark-file-1>"
        , "<META HTTP-EQUIV=\"Content-Type\" CONTENT=\"text/html; charset=UTF-8\">"
        , "<TITLE>Bookmarks</TITLE>"
        , "<H1>Bookmarks</H1>"
        , "<DL><p>"
        ]
            <> listed
            <> ["</DL><p>"]

------------------------------------------------------------------------
-- Reading a file
------------------------------------------------------------------------

-- | The URL, the title, the tags, whether the bookmark is read, the seconds since 1970, and the losses.
data Described = Described Text Text Text ArticleState (Maybe Integer) [Loss]
    deriving stock (Eq, Show)

described :: Bookmark -> Described
described bookmark =
    Described
        (renderWebUrl (bookmarkUrl bookmark))
        (renderTitle (bookmarkTitle bookmark))
        (renderTags (bookmarkTags bookmark))
        (bookmarkState bookmark)
        (floor . (`diffUTCTime` epoch) <$> bookmarkTime bookmark)
        (bookmarkLosses bookmark)

found :: ByteString -> [(Int, Maybe Described)]
found = map (either ((,Nothing) . unusableLine) (\bookmark -> (bookmarkLine bookmark, Just (described bookmark)))) . entries

-- | A file begins with the name of the format, which every program writes.
named :: ByteString -> ByteString
named = ("<!DOCTYPE NETSCAPE-Bookmark-file-1>" <>)

-- | A file without bookmarks is an error of its own.
entries :: ByteString -> [Either Unusable Bookmark]
entries file = case readBookmarkFile (named file) of
    Left NoBookmarks -> []
    result -> valid result

plain :: Text -> Text -> Described
plain url title = Described url title "" Unread Nothing []

-- | An import reads the time of an article only if it is after 1970.
expected :: Article -> Described
expected stored = Described (renderWebUrl (articleUrl stored)) (renderTitle (articleTitle stored)) (renderTags (articleTags stored)) (articleState stored) (if seconds > 0 then Just seconds else Nothing) []
  where
    seconds = floor (articleCreatedAt stored `diffUTCTime` epoch)

programs :: [(ByteString, [(Int, Maybe Described)])]
programs =
    [ -- Chromium

        ( Char8.intercalate
            "\r\n"
            [ "<!DOCTYPE NETSCAPE-Bookmark-file-1>"
            , "<!-- This is an automatically generated file.\r\n     It will be read and overwritten.\r\n     DO NOT EDIT! -->"
            , "<META HTTP-EQUIV=\"Content-Type\" CONTENT=\"text/html; charset=UTF-8\">"
            , "<TITLE>Bookmarks</TITLE>"
            , "<H1>Bookmarks</H1>"
            , "<DL><p>"
            , "    <DT><H3 ADD_DATE=\"1766600000\" LAST_MODIFIED=\"0\" PERSONAL_TOOLBAR_FOLDER=\"true\">Bookmarks bar</H3>"
            , "    <DL><p>"
            , "        <DT><A HREF=\"https://example.com/?a=1&b=2\" ADD_DATE=\"1766600000\" ICON=\"data:image/png;base64,iVBORw0KGgo=\">It&#39;s &lt;b&gt;</A>"
            , "        <DT><A HREF=\"javascript:alert('<a href=%22x%22>')\" ADD_DATE=\"0\">Bookmarklet</A>"
            , "        <DT><A HREF=\"https://example.com/2\" ADD_DATE=\"0\"></A>"
            , "    </DL><p>"
            , "</DL><p>"
            , ""
            ]
        ,
            [ (11, Just (Described "https://example.com/?a=1&b=2" "It's <b>" "" Unread (Just 1766600000) []))
            , (12, Nothing)
            , (13, Just (plain "https://example.com/2" "https://example.com/2"))
            ]
        )
    , -- Firefox

        ( Char8.unlines
            [ "<DL><p>"
            , "    <HR>"
            , "    <DT><A HREF=\"place:sort=8&amp;maxResults=10\" ADD_DATE=\"1766600000\">Most Visited</A>"
            , "    <DT><A HREF=\"https://example.com/%C3%BC\" ADD_DATE=\"1766600000\" LAST_MODIFIED=\"1766600001\" ICON_URI=\"fake-favicon-uri:https://example.com/\" SHORTCUTURL=\"x\" TAGS=\"Books,food &amp; drink\">Gr\xc3\xb6\xc3\x9f\&e</A>"
            , "    <DD>A description with <a link"
            , "</DL>"
            ]
        ,
            [ (3, Nothing)
            , (4, Just (Described "https://example.com/%C3%BC" "Größe" "books, food & drink" Unread (Just 1766600000) []))
            , (5, Nothing)
            ]
        )
    , -- linkding, which ends lines with both characters in the other order and doesn’t escape the URL.

        ( Char8.intercalate
            "\n\r"
            [ "<DL><p>"
            , "<DT><A HREF=\"https://example.com/?a=1&copy=2\" ADD_DATE=\"1766600000\" LAST_MODIFIED=\"1766600001\" PRIVATE=\"1\" TOREAD=\"0\" TAGS=\"books\">Title</A>"
            , "<DD>Description[linkding-notes]Notes[/linkding-notes]"
            , "<DT><A HREF=\"https://example.com/?a=\"b>c\"\" ADD_DATE=\"1766600000\" TOREAD=\"1\" TAGS=\"\">Title</A>"
            , "</DL><p>"
            ]
        ,
            [ (2, Just (Described "https://example.com/?a=1&copy=2" "Title" "books" Read (Just 1766600000) []))
            , (4, Nothing)
            ]
        )
    , -- Safari

        ( "<!DOCTYPE NETSCAPE-Bookmark-file-1>\n\t<HTML>\n<DT><H3 FOLDED id=\"com.apple.ReadingList\">Reading List</H3>\n<DL><p>\n\t<DT><A HREF=\"https://example.com/\">Title</A>\n</DL><p>\n</HTML>\n"
        , [(5, Just (plain "https://example.com/" "Title"))]
        )
    ]

forms :: [ByteString]
forms =
    [ "<DT><A HREF=\"https://example.com/\">Title</A>"
    , "<li><a href='https://example.com/'>Title</a>"
    , "<a href=https://example.com/>Title</a >"
    , "<a\n  class=\"b>c\"\n  Href = \"\thttps://example.com/ \"\n>\n  Title\n</A\n>"
    , "<a/href=https://example.com/ HREF=ftp://example.com/>Title</a>"
    , "<a hrefs=a xhref=b href=\"https&#58;//example.com/\" / >Title</a>"
    , "\xef\xbb\xbf<!--<A HREF=\"https://example.com/\">Title</A>-->\xff"
    ]

unusable :: [ByteString]
unusable =
    [ "<A HREF=\"about:config\">Title</A>"
    , "<A HREF=\"\">Title</A>"
    , "<A HREF>Title</A>"
    , "<A HREF=\"https://example.com:8080/\">Title</A>"
    , "<A HREF=\"https://example.com/\xfc\">Title</A>"
    , "<A HREF=\"https://example.com/" <> Char8.replicate 9000 'a' <> "\">Title</A>"
    , "<A HREF=\"https://example.com/" <> Char8.replicate 100000 'a' <> "\">Title</A>"
    , "<A HREF=\"https://example.com/>Title</A>"
    , "<A HREF=\"https://example.com/\" TAGS='a>Title</A>"
    , "<A HREF=\"https://example.com/\""
    , "<A HREF=\"https://example.com/\" ADD_DATE="
    , "<A HREF="
    , "<A HREF=\"https://example.com/\" ADD_DATE=\"1 TAGS=\"books\">Title</A>"
    , "<A HREF='https://example.com/?a='b''>Title</A>"
    ]

-- | The letter A, for which nobody needs so many digits.
longReference :: ByteString
longReference = "&#" <> Char8.replicate 70000 '0' <> "65;"

-- | What a file can contain that keeps a search from recognizing the next tag.
fragments :: [ByteString]
fragments = ["<", ">", "\"", "'", "=", " ", "\n", "/", "a", "<a", "<a ", "</a>", "<A HREF=\"", "<a href='", "<a href=x>", "<a b=\"\n", "<a b='\n", " b=c", "<dt>", "<!--", "&", "&#", "https://example.com/", "\xff"]

------------------------------------------------------------------------
-- Reading a bookmark
------------------------------------------------------------------------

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

fixture :: Article
fixture = article "https://example.com/" "Title" "" Unread 0

epoch :: UTCTime
epoch = UTCTime (fromGregorian 1970 1 1) 0

genArticle :: Gen Article
genArticle = do
    title <- genText `suchThatMap` (rightToMaybe . mkTitle)
    tags <- genText `suchThatMap` (rightToMaybe . parseTags)
    url <- (("https://example.com/" <>) <$> genText) `suchThatMap` (rightToMaybe . parseWebUrl)
    state <- elements [Unread, Read]
    microseconds <- chooseInteger (-(10 ^ (17 :: Int)), 10 ^ (17 :: Int))
    pure (Article (articleId fixture) title url tags state (addUTCTime (fromInteger microseconds / 1000000) epoch))
  where
    rightToMaybe = either (const Nothing) Just

genText :: Gen Text
genText = Text.concat <$> listOf (elements ["a", "Z", "1", " ", "\n", ",", "&", "<", ">", "\"", "'", ";", "#", "=", "&amp;", "&lt;", "&#39;", "</A>", "<DT>", "\" ADD_DATE=\"0", "ü", "日", "\x202E"])
