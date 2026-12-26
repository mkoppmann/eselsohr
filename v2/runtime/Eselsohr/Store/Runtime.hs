{- |
Module      : Eselsohr.Store.Runtime
Description : Store capabilities of presented bearers

'withHost' runs a computation with the t'Collections' of a t'CollectionHost', which the executable constructs.
With these, 'present' turns the text of a bearer into the capabilities of its grant, or into 'Nothing' if the text is not a well-formed bearer.
It opens no file and authorizes nothing, so its result doesn’t reveal whether the collection exists.

> runEff $ \io -> withHost io host $ \collections ->
>     forM (present collections "v2.Ej5FZ-ibQtOkVkJmFBdAAA.AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8") $ \presented ->
>         listArticles (presentedReader presented) (unlimited OnlyUnread 1) Nothing

t'Presented' holds the capabilities of "Eselsohr.Store" for one bearer, and 'presentedCollection' names its collection for operator messages.
The bearer names the collection, so its capabilities reach no other collection’s file.
The web component depends on this library, but not on the storage adapter, so it never sees the bearer type, the bearer parser, or a connection.

Each operation waits for its turn with 'inTurn', opens the collection the bearer names, runs one protected operation with the clock of the host, and closes the connection before returning, so no connection outlives an operation.
If the previous operations with the same bearer take too long, the collection counts as busy.
It does so at once for the lookup of a grant if too many operations wait already, so a request has to start with this lookup.
A capability holds the bearer but no checked authority: every operation reloads the bearer’s grants in a fresh transaction, so revocation and expiry apply to the next call.
The capabilities catch no exceptions; unexpected exceptions and cancellation propagate after the brackets roll back an open transaction and close the connection, so a cancelled change can already be stored.
An addition draws the article’s identifier from the random generator of the host, whose quota limits the articles of each collection.
Issuing a link draws its identifier and its secret there, while the limits on the number of links are fixed.
A missing collection file and a denied bearer give the same denial, unless the whole directory is gone, which is a fault.
"Eselsohr.Store.Runtime.Result" translates every other failure.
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
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Eselsohr.Article (Article)
import Eselsohr.Id (CollectionId)
import Eselsohr.Store
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Store.Runtime.Result (editResult, operationResult, revised)
import Eselsohr.Store.Runtime.Turns (Step (..), inTurn)
import Eselsohr.Store.SQLite.Articles (StoreError)
import Eselsohr.Store.SQLite.Articles qualified as SQLite
import Eselsohr.Store.SQLite.Bearer (Bearer, bearerCollection, parseBearer)
import Eselsohr.Store.SQLite.Codec (StoredArticle)
import Eselsohr.Store.SQLite.Delete qualified as Delete
import Eselsohr.Store.SQLite.Descendants qualified as Descendants
import Eselsohr.Store.SQLite.Grants qualified as Grants
import Eselsohr.Store.SQLite.Links qualified as Links
import Eselsohr.Store.SQLite.Open (Connection, OpenError, withExistingCollection)
import Eselsohr.Store.SQLite.Open qualified as Open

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

bound :: forall e es. (e <: es) => IOE e -> CollectionHost -> Bearer -> Presented es
bound io host bearer =
    Presented
        { presentedCollection = bearerCollection bearer
        , presentedGrant = GrantReader $ operationAs First $ \connection -> Grants.describeGrant connection bearer clock
        , presentedReader =
            ArticleReader
                { readArticleImpl = \identifier ->
                    fmap (fmap revised) <$> operation (\connection -> SQLite.readArticle connection bearer clock identifier)
                , listArticlesImpl = \view focus ->
                    fmap (fmap revised) <$> operation (\connection -> SQLite.listArticles connection bearer clock view focus)
                }
        , presentedWriter =
            ArticleWriter
                { previewAdditionImpl = \url ->
                    operation $ \connection -> SQLite.previewAddition connection bearer clock (hostQuota host) url
                , addArticleImpl = \url title ->
                    operation $ \connection -> SQLite.addArticle connection bearer clock (hostQuota host) (SQLite.randomArticleId randomBytes) url title
                , editArticleImpl = \identifier changes (Revision expected) ->
                    edit $ \connection -> SQLite.editArticle connection bearer clock identifier changes expected
                , changeReadStateImpl = \identifier state (Revision expected) ->
                    edit $ \connection -> SQLite.changeReadState connection bearer clock identifier state expected
                , deleteArticleImpl = \identifier ->
                    operation $ \connection -> SQLite.deleteArticle connection bearer clock identifier
                }
        , presentedIssuer = LinkIssuer $ \request ->
            operation $ \connection -> Links.issueLink connection bearer clock Links.linkLimits randomBytes request
        , presentedInspector = LinkInspector $ operation $ \connection -> Descendants.listLinks connection bearer clock
        , presentedRevoker = LinkRevoker $ \identifier ->
            operation $ \connection -> Descendants.revokeLink connection bearer clock identifier
        , presentedDeleter = CollectionDeleter $ operation $ \connection -> Delete.deleteCollection connection bearer clock
        }
  where
    clock = hostClock host
    randomBytes = hostRandomBytes host

    operation :: (Connection -> IO (Either StoreError a)) -> Eff es (Either Failure a)
    operation = operationAs Further

    operationAs :: Step -> (Connection -> IO (Either StoreError a)) -> Eff es (Either Failure a)
    operationAs step = fmap operationResult . opened step

    edit :: (Connection -> IO (Either StoreError StoredArticle)) -> Eff es (Either EditFailure (Revised Article))
    edit = fmap (fmap revised . editResult) . opened Further

    opened :: Step -> (Connection -> IO a) -> Eff es (Either OpenError a)
    opened step use = effIO io $ do
        ended <- inTurn (hostTurns host) step bearer (withExistingCollection (hostDirectory host) (bearerCollection bearer) use)
        let result = fromMaybe (Left Open.Busy) ended
        case result of
            -- In a directory that was removed or replaced since the start, every collection would seem to be missing.
            Left Open.Missing -> hostInPlace host >>= \inPlace -> pure (if inPlace then result else Left Open.Unavailable)
            _ -> pure result
