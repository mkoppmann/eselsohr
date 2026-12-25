{- |
Module      : Eselsohr.Fetch.Addition
Description : Addition of an article with the title of its page

'addWithFetchedTitle' adds an article for a URL without a title, which it takes from the page behind this URL.
Its only authority is to write articles with the bound bearer and to learn the titles of public websites.

It fetches nothing unless 'previewAddition' says that the addition would be accepted, so nobody without the permission to add can make Eselsohr visit a website.
A fault ends it too, because the Store can report a busy collection before it has checked the bearer.
The fetch lies between two operations of the Store, so no transaction is open while a website takes its time.
Authority, quota, and stored URLs can change meanwhile, and 'addArticle' checks all of them again.

If the collection has a free place, a holder with ReadArticles learns without a fetch that a URL is already stored.
For any other holder, a stored URL is fetched like a new one, because a missing request or a shorter response time would tell that it is stored.

If the page has no title, nothing is checked again, so 'Nothing' doesn’t mean that the bearer is still valid.

> addWithFetchedTitle web (presentedWriter presented) url
-}
module Eselsohr.Fetch.Addition (addWithFetchedTitle) where

import Bluefin.Eff (Eff, type (<:))
import Eselsohr.Fetch (PublicWeb, fetchTitle)
import Eselsohr.Store (AddResult (..), ArticleWriter, Failure, addArticle, previewAddition)
import Eselsohr.WebUrl (WebUrl)

-- | Add an article with the title of its page, or add nothing and return 'Nothing' if 'fetchTitle' finds no title.
addWithFetchedTitle :: (e1 <: es, e2 <: es) => PublicWeb e1 -> ArticleWriter e2 -> WebUrl -> Eff es (Either Failure (Maybe AddResult))
addWithFetchedTitle web writer url = do
    previewed <- previewAddition writer url
    case previewed of
        Right Accepted -> do
            found <- fetchTitle web url
            case found of
                Nothing -> pure (Right Nothing)
                Just title -> fmap Just <$> addArticle writer url title
        refused -> pure (Just <$> refused)
