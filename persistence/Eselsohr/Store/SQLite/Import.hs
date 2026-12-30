{- |
Module      : Eselsohr.Store.SQLite.Import
Description : Protected import of bookmarks

'importBookmarks' adds an article for each bookmark whose URL is neither stored nor that of an earlier one, and changes no stored article.
It adds all of them in one transaction, or none if they exceed the quota.
Its request, like those of "Eselsohr.Store.SQLite.Articles", retains the checked bookmarks and can’t leave the transaction that checked them.
-}
module Eselsohr.Store.SQLite.Import
    ( importBookmarks
    ) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.Set qualified as Set
import Data.Time (UTCTime)
import Data.Traversable (for)
import Eselsohr.Article (Article (..))
import Eselsohr.Authorization (Operation (..))
import Eselsohr.BookmarkFile (Bookmark (..), bookmarkedArticles)
import Eselsohr.Id (ArticleId)
import Eselsohr.SQLite (Only (..))
import Eselsohr.Store (ImportResult (..))
import Eselsohr.Store.SQLite.Codec (StoredArticle (..), toArticleBytes, toArticleRow, wholeMicroseconds)
import Eselsohr.Store.SQLite.Internal.ArticleRows (articleInsertion, insertTags)
import Eselsohr.Store.SQLite.Internal.Authority (Authorized, Holder, authorizeAt, followedBy, runWriteTransaction)
import Eselsohr.Store.SQLite.Internal.Transaction
import Eselsohr.WebUrl (renderWebUrl)
import Numeric.Natural (Natural)

type role ImportRequest nominal

-- | The time is that of the check.
data ImportRequest tx = ImportRequest [Bookmark] UTCTime

importBookmarks :: Holder -> Natural -> IO ArticleId -> [Bookmark] -> IO (Either StoreError ImportResult)
importBookmarks holder quota generate bookmarks =
    runWriteTransaction holder $ checkImport bookmarks `followedBy` addNew quota generate

checkImport :: [Bookmark] -> Authorized WriteMode tx (ImportRequest tx)
checkImport bookmarks = ImportRequest bookmarks . snd <$> authorizeAt ImportArticles

addNew :: Natural -> IO ArticleId -> ImportRequest tx -> WriteTx tx ImportResult
addNew quota generate (ImportRequest bookmarks instant) = do
    urls <- query "SELECT url FROM article" ()
    let stored = Set.fromList (map fromOnly urls)
        urlOf = renderWebUrl . bookmarkUrl
        new = filter ((`Set.notMember` stored) . urlOf) (nubOrdOn urlOf bookmarks)
        free = max 0 (toInteger quota - toInteger (length urls))
    if toInteger (length new) > free
        then pure (NotEnoughPlaces (length new) (fromInteger free))
        else do
            identified <- for new $ \bookmark -> (,bookmark) <$> liftTxIO generate
            let articles = bookmarkedArticles (wholeMicroseconds instant) identified
            rows <- decoded (traverse (toArticleRow . (`StoredArticle` 0)) articles)
            executeMany articleInsertion rows
            insertTags [(toArticleBytes (articleId article), articleTags article) | article <- articles]
            pure (Imported new)
