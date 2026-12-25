{- |
Module      : Eselsohr.Store.Runtime
Description : Store capabilities of presented bearers and translation of SQLite results

'withHost' runs a computation with the t'Collections' of a t'CollectionHost', which the executable constructs.
With these, 'present' turns the text of a bearer into the capabilities of its grant, or into 'Nothing' if the text is not a well-formed bearer.
It opens no file and authorizes nothing, so its result doesn’t reveal whether the collection exists.

> runEff $ \io -> withHost io host $ \collections ->
>     forM (present collections "v2.Ej5FZ-ibQtOkVkJmFBdAAA.AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8") $ \presented ->
>         listArticles (presentedReader presented) AllArticles

t'Presented' holds the capabilities of "Eselsohr.Store" for one bearer, and 'presentedCollection' names its collection for operator messages.
The bearer names the collection, so its capabilities reach no other collection’s file.
The web component depends on this library, but not on the storage adapter, so it never sees the bearer type, the bearer parser, or a connection.
'resolveDirectory' resolves the collections directory once for the host.

Each operation opens the collection the bearer names, runs one protected operation with the clock of the host, and closes the connection before returning, so no connection outlives an operation.
A capability holds the bearer but no checked authority: every operation reloads the bearer’s grants in a fresh transaction, so revocation and expiry apply to the next call.
The capabilities catch no exceptions; unexpected exceptions and cancellation propagate after the opening and transaction brackets roll back and close the connection.
An addition draws the article’s identifier with 'randomArticleId'.

'describeResult', 'readResult', 'addResult', and 'editResult' translate the result of opening a collection and running a protected operation into the application-facing results of "Eselsohr.Store".
A missing collection file and a denied bearer both become a denial, so an unknown collection cannot be told apart from an unknown secret by its result.
Every other opening or storage failure becomes a t'StoreFault', never a denial; results a read or an addition cannot produce are faults as well.
-}
module Eselsohr.Store.Runtime
    ( -- * Serving collections
      CollectionHost
    , CollectionDirectory
    , resolveDirectory
    , Collections
    , withHost

      -- * Presenting bearers
    , Presented (..)
    , present

      -- * Result translation
    , describeResult
    , readResult
    , addResult
    , editResult
    , revised
    ) where

import Bluefin.Compound (useImplIn)
import Bluefin.Eff (Eff, (:&), type (<:))
import Bluefin.IO (IOE, effIO)
import Data.Text (Text)
import Eselsohr.Article (Article, ArticleState, Title)
import Eselsohr.Capability (Scope (..))
import Eselsohr.Id (ArticleId, CollectionId)
import Eselsohr.Store
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.SQLite.Articles (StoreError (..))
import Eselsohr.Store.SQLite.Articles qualified as SQLite
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, parseBearer)
import Eselsohr.Store.SQLite.Codec (StoredArticle (..))
import Eselsohr.Store.SQLite.Grants qualified as Grants
import Eselsohr.Store.SQLite.Open (CollectionDirectory, OpenError, mkCollectionDirectory, withExistingCollection)
import Eselsohr.Store.SQLite.Open qualified as Open
import Eselsohr.WebUrl (WebUrl)

------------------------------------------------------------------------
-- Serving collections
------------------------------------------------------------------------

-- | Resolve an existing collections directory, or 'Nothing' when it cannot be used.
resolveDirectory :: FilePath -> IO (Maybe CollectionDirectory)
resolveDirectory = fmap (either (const Nothing) Just) . mkCollectionDirectory

-- | The authority to present bearers to the collections of a host.
newtype Collections e = Collections (Text -> Maybe (Presented e))

-- | Run a computation with the collections of a host, whose capabilities end with it.
withHost :: (e1 <: es) => IOE e1 -> CollectionHost -> (forall e. Collections e -> Eff (e :& es) a) -> Eff es a
withHost io host use = useImplIn use $ Collections (fmap (bound io host) . parsed)
  where
    parsed = either (const Nothing) Just . parseBearer

------------------------------------------------------------------------
-- Presenting bearers
------------------------------------------------------------------------

-- | The capabilities of one bearer, and the collection it names, whose identifier is not a credential.
data Presented e = Presented
    { presentedCollection :: CollectionId
    , presentedGrant :: GrantReader e
    , presentedReader :: ArticleReader e
    , presentedWriter :: ArticleWriter e
    }

-- | The capabilities of the presented text, or 'Nothing' if it is not a well-formed bearer.
present :: Collections e -> Text -> Maybe (Presented e)
present (Collections presentText) = presentText

bound :: (e <: es) => IOE e -> CollectionHost -> Bearer -> Presented es
bound io host bearer =
    Presented
        { presentedCollection = bearerCollection bearer
        , presentedGrant = GrantReader (effIO io (describeBound host bearer))
        , presentedReader = ArticleReader (effIO io . readSelection host bearer)
        , presentedWriter =
            ArticleWriter
                { addArticleImpl = \url title -> effIO io (addStored host bearer url title)
                , changeTitleImpl = \identifier title expected -> effIO io (changeStoredTitle host bearer identifier title expected)
                , changeReadStateImpl = \identifier state expected -> effIO io (changeStoredState host bearer identifier state expected)
                }
        }

describeBound :: CollectionHost -> Bearer -> IO (Either ReadFailure GrantView)
describeBound (CollectionHost directory clock) bearer = do
    result <- withExistingCollection directory (bearerCollection bearer) $ \connection ->
        Grants.describeGrant connection bearer clock
    pure (describeResult result)

readSelection :: CollectionHost -> Bearer -> ArticleSelection -> IO (Either ReadFailure [Revised Article])
readSelection (CollectionHost directory clock) bearer selection = do
    let collection = bearerCollection bearer
    result <- withExistingCollection directory collection $ \connection ->
        SQLite.readArticles connection bearer clock (selectionScope collection selection)
    pure (readResult result)

addStored :: CollectionHost -> Bearer -> WebUrl -> Title -> IO (Either EditFailure ())
addStored (CollectionHost directory clock) bearer url title = do
    result <- withExistingCollection directory (bearerCollection bearer) $ \connection ->
        SQLite.addArticle connection bearer clock SQLite.randomArticleId url title
    pure (addResult result)

changeStoredTitle :: CollectionHost -> Bearer -> ArticleId -> Title -> Revision -> IO (Either EditFailure (Revised Article))
changeStoredTitle (CollectionHost directory clock) bearer identifier title (Revision expected) = do
    result <- withExistingCollection directory (bearerCollection bearer) $ \connection ->
        SQLite.changeTitle connection bearer clock identifier title expected
    pure (editResult result)

changeStoredState :: CollectionHost -> Bearer -> ArticleId -> ArticleState -> Revision -> IO (Either EditFailure (Revised Article))
changeStoredState (CollectionHost directory clock) bearer identifier state (Revision expected) = do
    result <- withExistingCollection directory (bearerCollection bearer) $ \connection ->
        SQLite.changeReadState connection bearer clock identifier state expected
    pure (editResult result)

-- | The scope of a selection within the bound collection.
selectionScope :: CollectionId -> ArticleSelection -> Scope
selectionScope collection = \case
    AllArticles -> WholeCollection collection
    SingleArticle identifier -> OneArticle collection identifier

------------------------------------------------------------------------
-- Result translation
------------------------------------------------------------------------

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

-- | Translate an opening failure or the result of a protected addition.
addResult :: Either OpenError (Either StoreError ()) -> Either EditFailure ()
addResult = \case
    Left err -> Left (maybe EditDenied EditFault (openFault err))
    Right (Left err) -> Left (addFailure err)
    Right (Right ()) -> Right ()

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

-- An addition takes no article identifier or revision, so those failures are faults.
addFailure :: StoreError -> EditFailure
addFailure = \case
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
