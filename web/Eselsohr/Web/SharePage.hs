{- |
Module      : Eselsohr.Web.SharePage
Description : The page with the forms for new links

The heading says what the links are about, because a link to the collection reveals far more than one to an article.
For an article that no longer exists, the page has a notice and no form, since a form for the collection in its place would share more than the holder chose.

Reading is chosen at first, and the other permissions are not, so a note says what happens without a choice if reading isn’t offered.
For the collection, another form creates a link for a feed reader, which only reads.
The owner also gets one for a link to one of the owner’s devices, so that the owner link itself can stay in a safe place.
Both links expire later, and one form couldn’t change its lifetime with its purpose without a script.
The link for a device can be a one-time link too, because it is often sent through a chat, but a feed reader couldn’t open one.
Only the form to share offers a limit of additions, which stands below the permission that it limits.
The stylesheet shows this limit and the notes about reading only while they matter for the checked permissions.
What a form sends in hidden fields, such as the scope, is stated in the text above them.

The action of each form has the query of this page, so opening the address again after a link was created leads back to the same forms.
-}
module Eselsohr.Web.SharePage
    ( Shared (..)
    , renderSharePage
    ) where

import Control.Monad (unless, when)
import Data.ByteString.Lazy (LazyByteString)
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Eselsohr.Article (Title, renderTitle)
import Eselsohr.Capability (Permission (..), Permissions, Scope (..), allPermissions, maxAdditions)
import Eselsohr.Id (ArticleId)
import Eselsohr.Listing (Limits, View (..), noLimits)
import Eselsohr.Store (DescribedGrant (..), GrantSummary (..))
import Eselsohr.Web.Address (returnAddress, sharingAddress)
import Eselsohr.Web.Form (permissionName, scopeName)
import Eselsohr.Web.Html (backLink, checkbox, describedBy, document, hiddenField, unknownLanguage)
import Eselsohr.Web.Offer (aboutLinks, isOwner, mayShareFeed, shareable, subjectOf)
import Eselsohr.Web.Wording (expiration, permissionTexts, withoutReading)
import Lucid

data Shared
    = SharedCollection
    | -- | The title is there if the holder may read it.
      SharedArticle ArticleId (Maybe Title)
    | -- | The article no longer exists, or the address contains a malformed identifier.
      SharedNothing

-- | The page for the presented bearer, whose holder came from this view of the list.
renderSharePage :: Text -> View -> DescribedGrant -> Shared -> LazyByteString
renderSharePage bearer view described@(DescribedGrant _ grant) = \case
    SharedCollection -> page "Share this collection" (back Nothing) $ do
        when feed (h2_ "With someone else")
        shareForm (action Nothing) WholeCollection described
        when feed $ do
            h2_ [id_ "feed"] "In a feed reader"
            feedForm (action Nothing) (viewLimits view) described
        when owner $ do
            h2_ "With one of your own devices"
            deviceForm (action Nothing)
    SharedArticle identifier title -> page "Share this article" (back (Just identifier)) $ do
        mapM_ (p_ unknownLanguage . strong_ . toHtml . renderTitle) title
        shareForm (action (Just identifier)) (OneArticle identifier) described
    SharedNothing ->
        page "Share this article" (back Nothing) $
            p_ [class_ "error"] "This article no longer exists, so it can’t be shared."
  where
    owner = isOwner grant
    feed = mayShareFeed grant
    action = sharingAddress bearer view
    back = returnAddress bearer view grant

page :: Text -> Text -> Html () -> LazyByteString
page heading address content = renderBS . document heading heading $ do
    content
    backLink address

------------------------------------------------------------------------
-- Forms
------------------------------------------------------------------------

shareForm :: Text -> Scope -> DescribedGrant -> Html ()
shareForm action scope described@(DescribedGrant _ grant) = do
    p_ "Everyone who has the link can use it until it expires, unless you make it a one-time link. Create a separate link for each person, so that each can be revoked without affecting the others."
    linkForm action scope $ do
        fieldset_ $ do
            legend_ "Whoever has the link can"
            mapM_ (uncurry choice) (permissionTexts subject Nothing offered)
            unless (null notes) (p_ [class_ "quiet without-reading", id_ "without-reading"] (toHtml (Text.unwords notes)))
            unless canRead (p_ [class_ "quiet"] "Without a choice, the link allows nothing.")
        limitedDaysField 7 "own-deadline" described
        oneTimeField "one-time"
        sharedNameField "Ben" "name-readers" described
        button_ [class_ "main"] "Create link"
  where
    offered = shareable grant scope
    canRead = ReadArticles `Set.member` offered
    subject = subjectOf scope
    notes = withoutReading subject Nothing offered
    choice permissions text
        | permissions == Set.singleton ReadArticles = permissionField (checked_ : describedBy ["without-reading" | not (null notes)]) permissions text
        | permissions == Set.singleton AddArticles = permissionField (describedBy ["with-reading" | canRead]) permissions text >> additionsField canRead
        | otherwise = permissionField [] permissions text

-- | The form for a link that only reads, which each person or feed reader should get for itself.
feedForm :: Text -> Limits -> DescribedGrant -> Html ()
feedForm action limits described = do
    p_ "A feed shows the newest articles in a feed reader. Create a link for each person who wants one, so that each can be revoked without affecting the others."
    p_ "The new link only allows reading all articles with their tags, until it expires. Whoever runs the feed reader can use it too, so a link that allows more has no feed."
    unless (limits == noLimits) (p_ "The feed only contains the articles that match your search, but the link allows reading all others too.")
    linkForm action WholeCollection $ do
        hiddenField "permission" (permissionName ReadArticles)
        limitedDaysField 90 "own-deadline-feed" described
        sharedNameField "Anna" "name-readers-feed" described
        button_ [class_ "main"] "Create feed link"

deviceForm :: Text -> Html ()
deviceForm action = do
    p_ "Use the new link on your phone or computer instead of the owner link, with which you opened this page. Keep the owner link in a safe place, because it allows everything and never expires."
    p_ "The new link allows reading all articles with their tags, and adding, changing, and deleting articles, until it expires."
    linkForm action WholeCollection $ do
        hiddenField "permission" (permissionNames (allPermissions `Set.difference` aboutLinks))
        permissionField [] aboutLinks "Let the device create further links, which can’t do more than its own"
        daysField 90 []
        oneTimeField "one-time-device"
        nameField "Phone" []
        button_ [class_ "main"] "Create link for a device"

linkForm :: Text -> Scope -> Html () -> Html ()
linkForm action scope fields = form_ [method_ "post", action_ action] $ do
    hiddenField "scope" (scopeName scope)
    fields

------------------------------------------------------------------------
-- Fields
------------------------------------------------------------------------

permissionField :: [Attribute] -> Permissions -> Text -> Html ()
permissionField attributes permissions = checkbox ([name_ "permission", value_ (permissionNames permissions)] <> attributes)

permissionNames :: Permissions -> Text
permissionNames = Text.unwords . map permissionName . Set.toList

-- | The limit of additions, which stands below the permission that it belongs to, with a warning if the link can also read.
additionsField :: Bool -> Html ()
additionsField readable = div_ [class_ "detail"] $ do
    when readable (p_ [class_ "with-reading", id_ "with-reading"] "The link also shows all articles, unless you uncheck reading.")
    label_ $ do
        "Add at most this many articles (optional) "
        input_ ([type_ "number", name_ "additions", min_ "1", max_ (Text.show maxAdditions)] <> describedBy ["additions-shared"])
    p_ [class_ "quiet", id_ "additions-shared"] "Everyone who has the link shares this number. Leave it empty for no limit."

-- | The limits are those of 'Eselsohr.Link.mkLifetime', so a browser sends no other lifetime.
daysField :: Int -> [Text] -> Html ()
daysField days context = label_ $ do
    "Days until the link expires "
    input_ ([type_ "number", name_ "days", value_ (Text.show days), min_ "1", max_ "36500", required_ ""] <> describedBy context)

-- | The same with the deadline of the presented link, which the new one can’t outlive, in a note that gets this identifier.
limitedDaysField :: Int -> Text -> DescribedGrant -> Html ()
limitedDaysField days note (DescribedGrant instant grant) = do
    daysField days [note | isJust deadline]
    mapM_ (\end -> p_ [class_ "quiet", id_ note] ("Your own link " <> toHtml (expiration instant end) <> ", and the new one no later.")) deadline
  where
    deadline = summaryExpiresAt grant

-- | The choice of a one-time link, with a note that gets this identifier.
oneTimeField :: Text -> Html ()
oneTimeField note = do
    checkbox ([name_ "one-time", value_ "yes"] <> describedBy [note]) "Make it a one-time link, which only works for whoever opens it first"
    p_ [class_ "quiet", id_ note] "A preview in a chat doesn’t use it up. Whoever opens it gets a new address with the same deadline, which works for everyone who has it."

-- | The name of a link for somebody else, with a note about who sees it, which gets this identifier.
sharedNameField :: Text -> Text -> DescribedGrant -> Html ()
sharedNameField example note (DescribedGrant _ grant) = do
    nameField example [note]
    p_ [class_ "quiet", id_ note] ("The name tells the link apart from others, for example when it should be revoked. Whoever opens the link doesn’t see it" <> if isOwner grant then "." else ", but those who gave you your own link may.")

nameField :: Text -> [Text] -> Html ()
nameField example context = label_ $ do
    "Name, such as “" <> toHtml example <> "” (optional) "
    input_ ([type_ "text", name_ "name"] <> unknownLanguage <> [maxlength_ "100", autocomplete_ "off"] <> describedBy context)
