{- |
Module      : Eselsohr.Store.Runtime
Description : Store capabilities of presented bearers

'withHost' runs a computation with the t'Collections' of a t'CollectionHost', which the executable constructs.
With these, 'present' turns the text of a bearer into the capabilities of its grant, or into 'Nothing' if the text is not a well-formed bearer.
It opens no file and authorizes nothing, so its result doesn’t reveal whether the collection exists.

> runEff $ \io -> withHost io host $ \collections ->
>     forM (present collections "v2.Ej5FZ-ibQtOkVkJmFBdAAA.AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8") $ \presented ->
>         listArticles (presentedReader presented) (View OnlyUnread 1) Nothing

t'Presented' holds the capabilities of "Eselsohr.Store" for one bearer, and 'presentedCollection' names its collection for operator messages.
The bearer names the collection, so its capabilities reach no other collection’s file.
The web component depends on this library, but not on the storage adapter, so it never sees the bearer type, the bearer parser, or a connection.

Each operation opens the collection the bearer names, runs one protected operation with the clock of the host, and closes the connection before returning, so no connection outlives an operation.
A capability holds the bearer but no checked authority: every operation reloads the bearer’s grants in a fresh transaction, so revocation and expiry apply to the next call.
The capabilities catch no exceptions; unexpected exceptions and cancellation propagate after the brackets roll back an open transaction and close the connection, so a cancelled change can already be stored.
An addition draws the article’s identifier from the random generator of the host, whose quota limits the articles of each collection.
Issuing a link draws its identifier and its secret there, while the limits on the number of links are fixed.
A missing collection file and a denied bearer give the same denial, and "Eselsohr.Store.Runtime.Result" translates every other failure.
-}
module Eselsohr.Store.Runtime
    ( -- * Serving collections
      CollectionHost
    , Collections
    , withHost

      -- * Presenting bearers
    , Presented (..)
    , present
    ) where

import Bluefin.Compound (useImplIn)
import Bluefin.Eff (Eff, (:&), type (<:))
import Bluefin.IO (IOE, effIO)
import Data.Text (Text)
import Eselsohr.Article (Article, ArticleState, Title)
import Eselsohr.Id (ArticleId, CapabilityId, CollectionId)
import Eselsohr.Link (LinkRequest)
import Eselsohr.Listing (Focus, Listing, View)
import Eselsohr.Store
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.Runtime.Result (editResult, operationResult, revised)
import Eselsohr.Store.SQLite.Articles qualified as SQLite
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, parseBearer)
import Eselsohr.Store.SQLite.Delete qualified as Delete
import Eselsohr.Store.SQLite.Descendants qualified as Descendants
import Eselsohr.Store.SQLite.Grants qualified as Grants
import Eselsohr.Store.SQLite.Links qualified as Links
import Eselsohr.Store.SQLite.Open (withExistingCollection)
import Eselsohr.WebUrl (WebUrl)

------------------------------------------------------------------------
-- Serving collections
------------------------------------------------------------------------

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
    , presentedIssuer :: LinkIssuer e
    , presentedInspector :: LinkInspector e
    , presentedRevoker :: LinkRevoker e
    , presentedDeleter :: CollectionDeleter e
    }

-- | The capabilities of the presented text, or 'Nothing' if it is not a well-formed bearer.
present :: Collections e -> Text -> Maybe (Presented e)
present (Collections presentText) = presentText

bound :: (e <: es) => IOE e -> CollectionHost -> Bearer -> Presented es
bound io host bearer =
    Presented
        { presentedCollection = bearerCollection bearer
        , presentedGrant = GrantReader (effIO io (describeBound host bearer))
        , presentedReader =
            ArticleReader
                { readArticleImpl = effIO io . readStored host bearer
                , listArticlesImpl = \view focus -> effIO io (listStored host bearer view focus)
                }
        , presentedWriter =
            ArticleWriter
                { previewAdditionImpl = effIO io . previewStored host bearer
                , addArticleImpl = \url title -> effIO io (addStored host bearer url title)
                , changeTitleImpl = \identifier title expected -> effIO io (changeStoredTitle host bearer identifier title expected)
                , changeReadStateImpl = \identifier state expected -> effIO io (changeStoredState host bearer identifier state expected)
                , deleteArticleImpl = effIO io . deleteStored host bearer
                }
        , presentedIssuer = LinkIssuer (effIO io . issueStored host bearer)
        , presentedInspector = LinkInspector (effIO io (inspectStored host bearer))
        , presentedRevoker = LinkRevoker (effIO io . revokeStored host bearer)
        , presentedDeleter = CollectionDeleter (effIO io (deleteStoredCollection host bearer))
        }

describeBound :: CollectionHost -> Bearer -> IO (Either Failure DescribedGrant)
describeBound host bearer = do
    result <- withExistingCollection (hostDirectory host) (bearerCollection bearer) $ \connection ->
        Grants.describeGrant connection bearer (hostClock host)
    pure (operationResult result)

readStored :: CollectionHost -> Bearer -> ArticleId -> IO (Either Failure (Maybe (Revised Article)))
readStored host bearer identifier = do
    result <- withExistingCollection (hostDirectory host) (bearerCollection bearer) $ \connection ->
        SQLite.readArticle connection bearer (hostClock host) identifier
    pure (fmap revised <$> operationResult result)

listStored :: CollectionHost -> Bearer -> View -> Maybe Focus -> IO (Either Failure (Listing (Revised Article)))
listStored host bearer view focus = do
    result <- withExistingCollection (hostDirectory host) (bearerCollection bearer) $ \connection ->
        SQLite.listArticles connection bearer (hostClock host) view focus
    pure (fmap revised <$> operationResult result)

previewStored :: CollectionHost -> Bearer -> WebUrl -> IO (Either Failure AddResult)
previewStored host bearer url = do
    result <- withExistingCollection (hostDirectory host) (bearerCollection bearer) $ \connection ->
        SQLite.previewAddition connection bearer (hostClock host) (hostQuota host) url
    pure (operationResult result)

addStored :: CollectionHost -> Bearer -> WebUrl -> Title -> IO (Either Failure AddResult)
addStored host bearer url title = do
    result <- withExistingCollection (hostDirectory host) (bearerCollection bearer) $ \connection ->
        SQLite.addArticle connection bearer (hostClock host) (hostQuota host) (SQLite.randomArticleId (hostRandomBytes host)) url title
    pure (operationResult result)

changeStoredTitle :: CollectionHost -> Bearer -> ArticleId -> Title -> Revision -> IO (Either EditFailure (Revised Article))
changeStoredTitle host bearer identifier title (Revision expected) = do
    result <- withExistingCollection (hostDirectory host) (bearerCollection bearer) $ \connection ->
        SQLite.changeTitle connection bearer (hostClock host) identifier title expected
    pure (revised <$> editResult result)

changeStoredState :: CollectionHost -> Bearer -> ArticleId -> ArticleState -> Revision -> IO (Either EditFailure (Revised Article))
changeStoredState host bearer identifier state (Revision expected) = do
    result <- withExistingCollection (hostDirectory host) (bearerCollection bearer) $ \connection ->
        SQLite.changeReadState connection bearer (hostClock host) identifier state expected
    pure (revised <$> editResult result)

deleteStored :: CollectionHost -> Bearer -> ArticleId -> IO (Either Failure ())
deleteStored host bearer identifier = do
    result <- withExistingCollection (hostDirectory host) (bearerCollection bearer) $ \connection ->
        SQLite.deleteArticle connection bearer (hostClock host) identifier
    pure (operationResult result)

issueStored :: CollectionHost -> Bearer -> LinkRequest -> IO (Either Failure IssueResult)
issueStored host bearer request = do
    result <- withExistingCollection (hostDirectory host) (bearerCollection bearer) $ \connection ->
        Links.issueLink connection bearer (hostClock host) Links.linkLimits (hostRandomBytes host) request
    pure (operationResult result)

inspectStored :: CollectionHost -> Bearer -> IO (Either Failure LinkList)
inspectStored host bearer = do
    result <- withExistingCollection (hostDirectory host) (bearerCollection bearer) $ \connection ->
        Descendants.listLinks connection bearer (hostClock host)
    pure (operationResult result)

revokeStored :: CollectionHost -> Bearer -> CapabilityId -> IO (Either Failure ())
revokeStored host bearer identifier = do
    result <- withExistingCollection (hostDirectory host) (bearerCollection bearer) $ \connection ->
        Descendants.revokeLink connection bearer (hostClock host) identifier
    pure (operationResult result)

deleteStoredCollection :: CollectionHost -> Bearer -> IO (Either Failure ())
deleteStoredCollection host bearer = do
    result <- withExistingCollection (hostDirectory host) (bearerCollection bearer) $ \connection ->
        Delete.deleteCollection connection bearer (hostClock host)
    pure (operationResult result)
