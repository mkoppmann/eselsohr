{- |
Module      : Eselsohr.Store.Runtime.Result
Description : Translation of SQLite results into Store results

'describeResult', 'readResult', 'unrevisedResult', and 'editResult' translate the result of opening a collection and running a protected operation into the application-facing results of "Eselsohr.Store".
A missing collection file and a denied bearer both become a denial, so an unknown collection cannot be told apart from an unknown secret by its result.
An edit also reports a missing article and an invalid, stale, or exhausted revision.
Every other opening or storage failure becomes a t'StoreFault', never a denial; results that a read, an addition, or a deletion cannot produce are faults as well.
'revised' translates a stored article with its revision.
-}
module Eselsohr.Store.Runtime.Result
    ( describeResult
    , readResult
    , unrevisedResult
    , editResult
    , revised
    ) where

import Eselsohr.Article (Article)
import Eselsohr.Store
import Eselsohr.Store.SQLite.Articles (StoreError (..))
import Eselsohr.Store.SQLite.Codec (StoredArticle (..))
import Eselsohr.Store.SQLite.Open (OpenError)
import Eselsohr.Store.SQLite.Open qualified as Open

-- | Translate an opening failure or the result of a protected grant description.
describeResult :: Either OpenError (Either StoreError GrantView) -> Either ReadFailure GrantView
describeResult = readOutcome id

-- | Translate an opening failure or the result of a protected read.
readResult :: Either OpenError (Either StoreError [StoredArticle]) -> Either ReadFailure [Revised Article]
readResult = readOutcome (map revised)

readOutcome :: (a -> b) -> Either OpenError (Either StoreError a) -> Either ReadFailure b
readOutcome convert = \case
    Left err -> Left (maybe ReadDenied ReadFault (openFault err))
    Right (Left err) -> Left (readFailure err)
    Right (Right value) -> Right (convert value)

-- | Translate an opening failure or the result of a protected addition or deletion, which take no revision.
unrevisedResult :: Either OpenError (Either StoreError a) -> Either EditFailure a
unrevisedResult = \case
    Left err -> Left (maybe EditDenied EditFault (openFault err))
    Right (Left err) -> Left (unrevisedFailure err)
    Right (Right value) -> Right value

-- | Translate an opening failure or the result of a protected edit.
editResult :: Either OpenError (Either StoreError StoredArticle) -> Either EditFailure (Revised Article)
editResult = \case
    Left err -> Left (maybe EditDenied EditFault (openFault err))
    Right (Left err) -> Left (editFailure err)
    Right (Right article) -> Right (revised article)

revised :: StoredArticle -> Revised Article
revised (StoredArticle article number) = Revised article (Revision number)

-- | The fault for an opening failure, or 'Nothing' for a missing collection file.
openFault :: OpenError -> Maybe StoreFault
openFault = \case
    Open.Missing -> Nothing
    Open.Busy -> Just Busy
    Open.InvalidMetadata -> Just Corrupt
    Open.Unavailable -> Just Unavailable
    Open.UnsupportedSchema -> Just Unavailable
    Open.DatabaseFault -> Just Unavailable

-- Each failure is matched explicitly, so a new StoreError needs a decision here.
readFailure :: StoreError -> ReadFailure
readFailure = \case
    StoreDenied -> ReadDenied
    StoreBusy -> ReadFault Busy
    StoreCorrupt -> ReadFault Corrupt
    StoreFault -> ReadFault Unavailable
    StoreTransactionActive -> ReadFault Unavailable
    StoreNotFound -> ReadFault Unavailable
    StoreInvalidRevision -> ReadFault Unavailable
    StoreConflict -> ReadFault Unavailable
    StoreRevisionExhausted -> ReadFault Unavailable

-- An addition or a deletion compares no revision and reports no missing article, so those failures are faults.
unrevisedFailure :: StoreError -> EditFailure
unrevisedFailure = \case
    StoreDenied -> EditDenied
    StoreBusy -> EditFault Busy
    StoreCorrupt -> EditFault Corrupt
    StoreFault -> EditFault Unavailable
    StoreTransactionActive -> EditFault Unavailable
    StoreNotFound -> EditFault Unavailable
    StoreInvalidRevision -> EditFault Unavailable
    StoreConflict -> EditFault Unavailable
    StoreRevisionExhausted -> EditFault Unavailable

editFailure :: StoreError -> EditFailure
editFailure = \case
    StoreDenied -> EditDenied
    StoreNotFound -> EditNotFound
    StoreInvalidRevision -> EditInvalidRevision
    StoreConflict -> EditConflict
    StoreRevisionExhausted -> EditRevisionExhausted
    StoreBusy -> EditFault Busy
    StoreCorrupt -> EditFault Corrupt
    StoreFault -> EditFault Unavailable
    StoreTransactionActive -> EditFault Unavailable
