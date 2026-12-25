{- |
Module      : Eselsohr.Store.SQLite.Export
Description : Reading all articles of a collection for an export

'allArticles' returns every article of a stored collection, in the order of the pages, while the application may use this collection.
It asks for no bearer, because only the operator calls it, who can read the file anyway, and it returns nothing about grants.

It reads the articles from a copy that 'withCheckedCopy' makes, which blocks the writes of the application for a shorter time than a query of all articles.
So a collection that can’t be backed up, for example because its owner deleted it, can’t be exported either.
A malformed article fails the export too, like the page that would show it.
-}
module Eselsohr.Store.SQLite.Export
    ( ExportError (..)
    , allArticles
    ) where

import Control.Exception (handle)
import Data.Bifunctor (bimap)
import Database.SQLite.Simple qualified as SQL
import Eselsohr.Article (Article)
import Eselsohr.Id (CollectionId)
import Eselsohr.Store.SQLite.Articles (articleColumns)
import Eselsohr.Store.SQLite.Backup (BackupError (..), withCheckedCopy)
import Eselsohr.Store.SQLite.Codec (ArticleRow, CodecError, StoredArticle (..), catchConversionErrors, fromArticleRow)
import Eselsohr.Store.SQLite.Open (CollectionDirectory, Connection)

data ExportError
    = -- | The collection can’t be opened or copied, or the copy isn’t a complete collection.
      CopyFailed BackupError
    | MalformedArticle
    deriving stock (Eq, Show)

-- | The time is the one of 'withCheckedCopy'.
allArticles :: Double -> CollectionDirectory -> CollectionId -> IO (Either ExportError [Article])
allArticles seconds directory collection = do
    selected <- withCheckedCopy seconds directory collection selectRows
    pure $ case selected of
        Left err -> Left (CopyFailed err)
        Right rows -> bimap (const MalformedArticle) (map storedArticle) (rows >>= traverse fromArticleRow)

-- | A text that isn’t UTF-8 belongs to a malformed article, and is no error of the copy.
selectRows :: Connection -> IO (Either BackupError (Either CodecError [ArticleRow]))
selectRows copy =
    handle (\(_ :: SQL.SQLError) -> pure (Left NotCopied)) $
        Right <$> catchConversionErrors (SQL.query_ copy (articleColumns <> " ORDER BY created_at DESC, id"))
