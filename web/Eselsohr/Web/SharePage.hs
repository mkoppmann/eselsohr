{- |
Module      : Eselsohr.Web.SharePage
Description : The page with the forms for new links

The heading says what the links are about, because a link to the collection reveals far more than one to an article.
For an article that no longer exists, the page has a notice and no form, since a form for the collection in its place would share more than the holder chose.

Reading is chosen at first, and the other permissions are not, so a note says what happens without a choice if reading isn’t offered.
The owner gets a second form for a link to one of the owner’s devices, which expires later, so that the owner link itself can stay in a safe place.
One form couldn’t change its lifetime with its purpose without a script.
Both offer a one-time link, because the link for a device is often sent through a chat too.
Only the form to share offers a limit of additions, which stands below the permission that it limits.
The stylesheet shows this limit and the notes about reading only while they matter for the checked permissions.
What a form sends in hidden fields, the scope and the permissions of a device, is stated in the text above them.

The action of both forms has the query of this page, so opening the address again after a link was created leads back to the same forms.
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
import Eselsohr.Capability (Permission (..), Permissions, maxAdditions)
import Eselsohr.Id (ArticleId)
import Eselsohr.Link (LinkScope (..))
import Eselsohr.Listing (View)
import Eselsohr.Store (DescribedGrant (..), GrantView (..))
import Eselsohr.Web.Form (permissionName, scopeName)
import Eselsohr.Web.Html (backLink, describedBy, document, unknownLanguage)
import Eselsohr.Web.Offer (aboutLinks, isOwner, shareable, subjectOf)
import Eselsohr.Web.Page (returnAddress)
import Eselsohr.Web.View (renderShared)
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
renderSharePage presented listed described@(DescribedGrant _ view) = \case
    SharedCollection -> page "Share this collection" (back Nothing) $ do
        when owner (h2_ "With someone else")
        shareForm (action Nothing) LinkToCollection described
        when owner $ do
            h2_ "With one of your own devices"
            deviceForm (action Nothing)
    SharedArticle identifier title -> page "Share this article" (back (Just identifier)) $ do
        mapM_ (p_ unknownLanguage . strong_ . toHtml . renderTitle) title
        shareForm (action (Just identifier)) (LinkToArticle identifier) described
    SharedNothing ->
        page "Share this article" (back Nothing) $
            p_ [class_ "error"] "This article no longer exists, so it can’t be shared."
  where
    owner = isOwner view
    action article = "/b/" <> presented <> "/link" <> renderShared listed article
    back = returnAddress presented listed view

page :: Text -> Text -> Html () -> LazyByteString
page heading address content = renderBS . document heading heading $ do
    content
    backLink address

------------------------------------------------------------------------
-- Forms
------------------------------------------------------------------------

shareForm :: Text -> LinkScope -> DescribedGrant -> Html ()
shareForm action scope (DescribedGrant instant view) = do
    p_ "Everyone who has the link can use it until it expires, unless you make it a one-time link."
    linkForm action scope $ do
        fieldset_ $ do
            legend_ "Whoever has the link can"
            mapM_ (uncurry choice) (permissionTexts subject Nothing offered)
            unless (null notes) (p_ [class_ "quiet without-reading", id_ "without-reading"] (toHtml (Text.unwords notes)))
            unless canRead (p_ [class_ "quiet"] "Without a choice, the link allows nothing.")
        daysField 7 ["own-deadline" | isJust deadline]
        mapM_ (\end -> p_ [class_ "quiet", id_ "own-deadline"] ("Your own link " <> toHtml (expiration instant end) <> ", and the new one no later.")) deadline
        oneTimeField "one-time"
        nameField "Book club" ["name-readers"]
        p_ [class_ "quiet", id_ "name-readers"] (if isJust deadline then "Whoever opens the link doesn’t see its name, but those who gave you your own link may." else "Whoever opens the link doesn’t see its name.")
        button_ [class_ "main"] "Create link"
  where
    offered = shareable view scope
    canRead = ReadArticles `Set.member` offered
    subject = subjectOf scope
    notes = withoutReading subject Nothing offered
    choice permissions text
        | permissions == Set.singleton ReadArticles = permissionField (checked_ : describedBy ["without-reading" | not (null notes)]) permissions text
        | permissions == Set.singleton AddArticles = permissionField (describedBy ["with-reading" | canRead]) permissions text >> additionsField canRead
        | otherwise = permissionField [] permissions text
    deadline = viewExpiresAt view

deviceForm :: Text -> Html ()
deviceForm action = do
    p_ "Use the new link on your phone or computer instead of the owner link, with which you opened this page. Keep the owner link in a safe place, because it allows everything and never expires."
    p_ "The new link allows reading all articles with their tags, and adding, changing, and deleting articles, until it expires."
    linkForm action LinkToCollection $ do
        input_ [type_ "hidden", name_ "permission", value_ (permissionNames (Set.fromList [minBound .. maxBound] `Set.difference` aboutLinks))]
        permissionField [] aboutLinks "Let the device create further links, which can’t do more than its own"
        daysField 90 []
        oneTimeField "one-time-device"
        nameField "Phone" []
        button_ [class_ "main"] "Create link for a device"

linkForm :: Text -> LinkScope -> Html () -> Html ()
linkForm action scope fields = form_ [method_ "post", action_ action] $ do
    input_ [type_ "hidden", name_ "scope", value_ (scopeName scope)]
    fields

------------------------------------------------------------------------
-- Fields
------------------------------------------------------------------------

permissionField :: [Attribute] -> Permissions -> Text -> Html ()
permissionField attributes permissions = checkbox ([name_ "permission", value_ (permissionNames permissions)] <> attributes)

checkbox :: [Attribute] -> Text -> Html ()
checkbox attributes text = label_ [class_ "choice"] $ do
    input_ (type_ "checkbox" : attributes)
    " " <> toHtml text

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

-- | The choice of a one-time link, with a note that gets this identifier.
oneTimeField :: Text -> Html ()
oneTimeField note = do
    checkbox ([name_ "one-time", value_ "yes"] <> describedBy [note]) "Make it a one-time link, which only works for whoever opens it first"
    p_ [class_ "quiet", id_ note] "A preview in a chat doesn’t use it up. Whoever opens it gets a new address with the same deadline, which works for everyone who has it."

nameField :: Text -> [Text] -> Html ()
nameField example context = label_ $ do
    "Name, such as “" <> toHtml example <> "” (optional) "
    input_ ([type_ "text", name_ "name"] <> unknownLanguage <> [maxlength_ "100", autocomplete_ "off"] <> describedBy context)
