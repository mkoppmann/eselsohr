{- |
Module      : Eselsohr.Store.Runtime.Result
Description : Translation of SQLite results into Store results

'operationResult' and 'editResult' translate the result of opening a collection and running a protected operation into the application-facing results of "Eselsohr.Store".
A missing collection file and a denied bearer both become a denial, so an unknown collection cannot be told apart from an unknown secret by its result.
An edit also reports a missing article and an invalid, stale, or exhausted revision.
Every other opening or storage failure becomes a t'StoreFault', never a denial; results that only an edit can produce are faults for any other operation.
'revised' translates a stored article with its revision.
-}
module Eselsohr.Store.Runtime.Result
    ( operationResult
    , editResult
    , revised
    ) where

import Data.Bifunctor (first)
import Eselsohr.Article (Article)
import Eselsohr.Store
import Eselsohr.Store.SQLite.Articles (StoreError (..))
import Eselsohr.Store.SQLite.Codec (StoredArticle (..))
import Eselsohr.Store.SQLite.Open (OpenError)
import Eselsohr.Store.SQLite.Open qualified as Open

-- | Translate an opening failure or the result of a protected operation without a revision: a description, a read, an addition, or a deletion.
operationResult :: Either OpenError (Either StoreError a) -> Either Failure a
operationResult = either (Left . openFailure) (first operationFailure)

-- | Translate an opening failure or the result of a protected edit.
editResult :: Either OpenError (Either StoreError a) -> Either EditFailure a
editResult = either (Left . OperationFailed . openFailure) (first editFailure)

-- | A stored article with its revision.
revised :: StoredArticle -> Revised Article
revised (StoredArticle article number) = Revised article (Revision number)

openFailure :: OpenError -> Failure
openFailure = \case
    Open.Missing -> Denied
    Open.Busy -> Fault Busy
    Open.InvalidMetadata -> Fault Corrupt
    Open.Unavailable -> Fault Unavailable
    Open.UnsupportedSchema -> Fault Unavailable
    Open.DatabaseFault -> Fault Unavailable

-- Each failure is matched explicitly, so a new StoreError needs a decision here, which also applies to edits.
operationFailure :: StoreError -> Failure
operationFailure = \case
    StoreDenied -> Denied
    StoreBusy -> Fault Busy
    StoreCorrupt -> Fault Corrupt
    StoreFault -> Fault Unavailable
    StoreUnconfirmed -> Fault Unavailable
    StoreTransactionActive -> Fault Unavailable
    StoreNotFound -> Fault Unavailable
    StoreInvalidRevision -> Fault Unavailable
    StoreConflict -> Fault Unavailable
    StoreRevisionExhausted -> Fault Unavailable

editFailure :: StoreError -> EditFailure
editFailure = \case
    StoreNotFound -> EditNotFound
    StoreInvalidRevision -> EditInvalidRevision
    StoreConflict -> EditConflict
    StoreRevisionExhausted -> EditRevisionExhausted
    err -> OperationFailed (operationFailure err)
