{- |
Module      : Eselsohr.Web.ImportPage
Description : The page with the form for an import, and the report of one

Whoever comes from a browser starts here, so the page says where to get the file.
-}
module Eselsohr.Web.ImportPage
    ( ImportProblem (..)
    , renderImportPage
    , ImportReport (..)
    , renderReport
    ) where

import Control.Monad (forM_, unless, when)
import Data.ByteString.Lazy (LazyByteString)
import Data.List (intersperse, partition)
import Data.Maybe (catMaybes, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (Title, renderTitle)
import Eselsohr.BookmarkFile (Bookmark (..), FileError (..), Loss (..), Unusable (..))
import Eselsohr.Web.Html (backLink, document, isolated, textField)
import Eselsohr.Web.Route (Action (..), actionPath, bearerPath)
import Lucid

-- | Why nothing was imported.
data ImportProblem
    = UnusableFile FileError
    | -- | The number of new articles, and the smaller one of free places.
      TooFewPlaces Int Int
    deriving stock (Eq, Show)

-- | The page for the presented bearer, after a file that was rejected or before any.
renderImportPage :: Text -> Maybe ImportProblem -> LazyByteString
renderImportPage bearer problem = renderBS . document title heading $ do
    p_ "Export the bookmarks of your browser as an HTML file first, usually in the menu of its bookmark manager on a computer. The files of other bookmark managers and of Eselsohr itself work too."
    form_ [method_ "post", action_ (actionPath bearer ImportBookmarks), enctype_ "multipart/form-data"] $ do
        textField "file-problem" (toHtml . problemText <$> problem) ["file-limits"] "Bookmark file" [type_ "file", name_ "file", accept_ ".html,.htm,text/html", required_ ""]
        p_ [id_ "file-limits", class_ "quiet"] "At most 16 MB and 20,000 bookmarks."
        p_ "Tags are kept, but folders and descriptions are not, and the bookmarks of a browser become unread articles. Articles that this collection already contains stay as they are. All others are added together, even if you deleted them before, and can only be deleted one by one."
        button_ "Import"
    backLink (bearerPath bearer)
  where
    heading = "Import bookmarks"
    title = (if isJust problem then "Not imported: " else "") <> heading

problemText :: ImportProblem -> Text
problemText problem =
    "Nothing was imported, because " <> case problem of
        UnusableFile OtherFormat -> "this is no file with exported bookmarks. Choose the HTML file that the browser or the bookmark manager exports, not a backup or the page of a website."
        UnusableFile NoBookmarks -> "the file contains no bookmarks."
        UnusableFile TooManyBookmarks -> "the file contains more than 20,000 bookmarks. Remove some lines of the file with a text editor."
        TooFewPlaces new free -> "the file contains " <> counted new "new article" <> ", but the collection has " <> (if free == 0 then "no" else "only " <> Text.show free) <> " free " <> (if free == 1 then "place" else "places") <> ". Remove some lines of the file with a text editor, or ask the operator of this server for more places."

-- | The unusable bookmarks, the number of the others, and those of them that became articles.
data ImportReport = ImportReport [Unusable] Int [Bookmark]

{- | The page after an import, which names the first 50 bookmarks of each kind that lost something, so that their holder can add or correct them by hand.
The names and the lines come from the file, so nothing here is about the collection of somebody else.
-}
renderReport :: Text -> ImportReport -> LazyByteString
renderReport bearer (ImportReport unusable usable added) = renderBS . document heading heading $ do
    p_ [class_ "notice"] (toHtml (sentence (length added) "article" "added") <> ".")
    when (length added > 1 && any (isJust . bookmarkTime) added) $ p_ "The list sorts them by the time of their bookmarks, so older ones are further down."
    when (known > 0) $ p_ (toHtml (sentence known "bookmark" "left out") <> ", because the collection or an earlier line of the file already contained the URL.")
    listed (entries refused) "bookmark" "left out, because of a broken entry, or an address with a port, a user name, or something else that Eselsohr doesn’t store:"
    listed (entries others) "bookmark" "left out, because of an address that doesn’t begin with http or https:"
    listed (losing LostTitle) "article" "added with another title, because the one in the file is too long or invalid:"
    listed (losing LostTags) "article" "added without some tags, because these are invalid or come after the tenth:"
    backLink (bearerPath bearer)
  where
    heading = "Import finished"
    known = usable - length added
    losing loss = [(bookmarkLine bookmark, Just (bookmarkTitle bookmark), Nothing) | bookmark <- added, loss `elem` bookmarkLosses bookmark]
    entries bookmarks = [(line, name, address) | Unusable line name address <- bookmarks]
    -- Those of the browser itself would otherwise hide a website among the first.
    (others, refused) = partition (maybe False (leadsElsewhere . renderTitle) . unusableAddress) unusable
    leadsElsewhere address = not (any (`Text.isPrefixOf` Text.toLower address) ["http:", "https:"])

-- | At most 50 bookmarks with their lines, titles, and addresses.
listed :: [(Int, Maybe Title, Maybe Title)] -> Text -> Text -> Html ()
listed found noun what = unless (null found) $ do
    p_ (toHtml (sentence (length found) noun what))
    ul_ $ do
        forM_ (take 50 found) $ \(line, name, address) -> li_ $ do
            let known = map (isolated . renderTitle) (catMaybes [name, address])
            sequence_ (intersperse ", " known <> [" " | not (null known)])
            toHtml ("(line " <> Text.show line <> ")")
        when (length found > 50) $ li_ (toHtml ("and " <> Text.show (length found - 50) <> " more"))

-- | Such as “2 articles were added”.
sentence :: Int -> Text -> Text -> Text
sentence number noun what = counted number noun <> (if number == 1 then " was " else " were ") <> what

counted :: Int -> Text -> Text
counted number noun = (if number == 0 then "No" else Text.show number) <> " " <> noun <> (if number == 1 then "" else "s")
