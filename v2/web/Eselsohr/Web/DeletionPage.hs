{- |
Module      : Eselsohr.Web.DeletionPage
Description : The page on which the owner deletes the collection

'renderDeletionPage' says what a deletion ends and what it doesn’t reach, and contains the form that posts to @/b/\<bearer\>/delete-collection@.
It shows the number of articles, because a collection has no name by which an owner of several could recognize it.

The checkbox has a name, so the server receives it and doesn’t depend on the browser to ask for a confirmation.
After a submission without it, the page says that nothing was deleted.
-}
module Eselsohr.Web.DeletionPage (renderDeletionPage) where

import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Web.Html (document)
import Eselsohr.Web.Page (describedBy, invalidValue)
import Lucid

-- | The page for the presented bearer after a submission without a confirmation, or before any, with the number of articles.
renderDeletionPage :: Text -> Bool -> Int -> LazyByteString
renderDeletionPage presented unconfirmed count = renderBS . document title heading $ do
    p_ ("This collection contains " <> articles <> ".")
    p_ "Deleting it removes every article permanently and ends every link to it, including the one that you are using."
    p_ "Backups of the server can still contain the collection."
    form_ [class_ "delete", method_ "post", action_ ("/b/" <> presented <> "/delete-collection")] $ do
        mconcat [p_ [id_ problem, class_ "error"] "Nothing was deleted, because this confirmation was missing." | unconfirmed]
        label_ [class_ "choice"] $ do
            input_ ([type_ "checkbox", name_ "confirm", value_ "yes", required_ ""] <> mconcat [invalidValue : describedBy [problem] | unconfirmed])
            " Delete the collection with all its articles permanently"
        button_ "Delete collection"
    nav_ (a_ [href_ ("/b/" <> presented)] "Back to your page")
  where
    heading = "Delete this collection"
    title = (if unconfirmed then "Not deleted: " else "") <> heading
    problem = "confirm-problem"
    articles = case count of
        0 -> "no articles"
        1 -> "1 article"
        _ -> toHtml (Text.show count) <> " articles"
