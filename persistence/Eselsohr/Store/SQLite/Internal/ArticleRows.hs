{-# LANGUAGE MultilineStrings #-}

{- |
Module      : Eselsohr.Store.SQLite.Internal.ArticleRows
Description : Selection and insertion of articles

Nothing here checks or authorizes anything.
-}
module Eselsohr.Store.SQLite.Internal.ArticleRows
    ( articleColumns
    , articleInsertion
    , insertTags
    ) where

import Data.ByteString (ByteString)
import Eselsohr.Article (Tags, renderTag, tagList)
import Eselsohr.SQLite qualified as SQL
import Eselsohr.Store.SQLite.Internal.Transaction (WriteTx, executeMany)

{- | The query for an 'Eselsohr.Store.SQLite.Codec.ArticleRow' without its conditions.
The tags are joined like those of 'Eselsohr.Article.renderTags', so the decoded article shows whether each of them is valid.
-}
articleColumns :: SQL.Statement
articleColumns =
    """
    SELECT
      id, title, url,
      (SELECT coalesce(group_concat(tag, ', ' ORDER BY tag), '') FROM article_tag WHERE article_id = article.id),
      state, created_at, revision
    FROM article
    """

-- | The insertion of an 'Eselsohr.Store.SQLite.Codec.ArticleRow', which leaves out its tags.
articleInsertion :: SQL.Statement
articleInsertion = "INSERT INTO article (id, title, title_folded, url, state, created_at, revision) VALUES (?, ?, ?, ?, ?, ?, ?)"

-- | Insert the tags of articles without any, given their encoded identifiers.
insertTags :: [(ByteString, Tags)] -> WriteTx tx ()
insertTags tagged = executeMany "INSERT INTO article_tag (article_id, tag) VALUES (?, ?)" [(identifier, renderTag tag) | (identifier, tags) <- tagged, tag <- tagList tags]
