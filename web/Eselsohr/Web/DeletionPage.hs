{- |
Module      : Eselsohr.Web.DeletionPage
Description : The page on which the owner deletes the collection

The page shows the number of articles, because a collection has no name by which an owner of several could recognize it.
The checkbox has a name, so the server receives it and doesn’t depend on the browser to ask for a confirmation.
-}
module Eselsohr.Web.DeletionPage (renderDeletionPage) where

import Control.Monad (when)
import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Web.Html (backLink, checkbox, describedBy, document, invalidValue)
import Eselsohr.Web.Route (Action (..), actionPath, bearerPath, exportPath)
import Lucid

-- | The page for the presented bearer, after a submission without a confirmation or before any, with the number of articles.
renderDeletionPage :: Text -> Bool -> Int -> LazyByteString
renderDeletionPage bearer unconfirmed count = renderBS . document title heading $ do
    p_ ("This collection contains " <> articles <> ".")
    p_ "Deleting it removes every article permanently and ends every link to it, including the one that you are using."
    p_ "Backups of the server can still contain the collection."
    when (count > 0) $ do
        p_ "If you want to keep the articles, export them first. Firefox and Eselsohr can import the file with its tags, but Chrome ignores them."
        div_ [class_ "actions"] (a_ [href_ (exportPath bearer)] "Export bookmarks")
    form_ [class_ "delete", method_ "post", action_ (actionPath bearer DeleteCollection)] $ do
        when unconfirmed $ p_ [id_ problem, class_ "error"] "Nothing was deleted, because this confirmation was missing."
        checkbox
            ([name_ "confirm", value_ "yes", required_ ""] <> [invalidValue | unconfirmed] <> describedBy [problem | unconfirmed])
            "Delete the collection with all its articles permanently"
        button_ "Delete collection"
    backLink (bearerPath bearer)
  where
    heading = "Delete this collection"
    title = (if unconfirmed then "Not deleted: " else "") <> heading
    problem = "confirm-problem"
    articles = case count of
        0 -> "no articles"
        1 -> "1 article"
        _ -> toHtml (Text.show count) <> " articles"
