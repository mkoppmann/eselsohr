{- |
Module      : Eselsohr.Web.SharePage
Description : The page with the forms for new links

'renderSharePage' renders the page on which a holder creates links to what t'Shared' names: the whole collection or one article.
Its heading says which of them, because a link to the collection reveals far more than one to an article, and the title of an article appears below it if the holder may read it.
For an article that no longer exists, the page has a notice and no form, since a form for the collection in its place would share more than the holder chose.

The form for a link to share lists what such a link can permit, as 'shareable' of "Eselsohr.Web.Page" decides.
Each checkbox stands for one text of 'permissionTexts'.
Reading is chosen at first, and the other permissions are not, so a note says what happens without a choice if reading isn’t offered.

The owner, whose link is the only one without an expiration, gets a second form for a link to one of the owner’s devices.
It permits everything about the articles and expires later, so that the owner link itself can stay in a safe place.
There are two forms, because one form couldn’t change its lifetime with its purpose without a script.

Every choice of a form is visible: the lifetimes in their fields, and the permissions of a device in the text above.
The scope is a hidden field, which the heading states.
The action of both forms contains the view and the article as its query, like the address of this page, so opening the address again after a link was created leads back to the same forms.
The way back leads to the list of this view, at the place of the article.
-}
module Eselsohr.Web.SharePage
    ( Shared (..)
    , renderSharePage
    ) where

import Control.Monad (unless, when)
import Data.ByteString.Lazy (LazyByteString)
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Eselsohr.Article (Title, renderTitle)
import Eselsohr.Capability (Permission (..), Permissions)
import Eselsohr.Id (ArticleId)
import Eselsohr.Link (LinkScope (..))
import Eselsohr.Listing (View)
import Eselsohr.Store (GrantView (..))
import Eselsohr.Web.Form (permissionName, scopeName)
import Eselsohr.Web.Html (document)
import Eselsohr.Web.Page (aboutLinks, describedBy, renderDeadline, returnAddress, shareable)
import Eselsohr.Web.View (renderShared)
import Eselsohr.Web.Wording (Subject (..), permissionTexts, withoutReading)
import Lucid

-- | What the new links of a page are about.
data Shared
    = SharedCollection
    | -- | An article, with its title if the holder may read it.
      SharedArticle ArticleId (Maybe Title)
    | -- | The article no longer exists, or the address contains a malformed identifier.
      SharedNothing

-- | The page for the bearer, whose holder came from this view of the list.
renderSharePage :: Text -> View -> GrantView -> Shared -> LazyByteString
renderSharePage presented listed view = \case
    SharedCollection -> page "Share this collection" (back Nothing) $ do
        when owner (h2_ "With someone else")
        shareForm (action Nothing) LinkToCollection view
        when owner $ do
            h2_ "With one of your own devices"
            deviceForm (action Nothing)
    SharedArticle identifier title -> page "Share this article" (back (Just identifier)) $ do
        mapM_ (p_ [lang_ "", dir_ "auto"] . strong_ . toHtml . renderTitle) title
        shareForm (action (Just identifier)) (LinkToArticle identifier) view
    SharedNothing ->
        page "Share this article" (back Nothing) $
            p_ [class_ "error"] "This article no longer exists, so it can’t be shared."
  where
    owner = isNothing (viewExpiresAt view)
    action article = "/b/" <> presented <> "/link" <> renderShared listed article
    back = returnAddress presented listed view

page :: Text -> Text -> Html () -> LazyByteString
page heading address content = renderBS . document heading heading $ do
    content
    nav_ (a_ [href_ address] "Back to your page")

------------------------------------------------------------------------
-- Forms
------------------------------------------------------------------------

shareForm :: Text -> LinkScope -> GrantView -> Html ()
shareForm action scope view = do
    p_ "The link works for everyone who has it, also if it is forwarded, until it expires."
    linkForm action scope $ do
        fieldset_ $ do
            legend_ "Whoever has the link can"
            mapM_ (\(permissions, text) -> checkbox (if permissions == Set.singleton ReadArticles then reading else []) permissions text) (permissionTexts subject offered)
            unless (null notes) (p_ [class_ "quiet", id_ "without-reading"] (toHtml (Text.unwords notes)))
            unless (ReadArticles `Set.member` offered) (p_ [class_ "quiet"] "Without a choice, the link allows nothing.")
        daysField 7 ["own-deadline" | isJust deadline]
        mapM_ (p_ [class_ "quiet", id_ "own-deadline"] . ownDeadline) deadline
        nameField "Book club" ["name-readers"]
        p_ [class_ "quiet", id_ "name-readers"] (if isJust deadline then "Whoever opens the link doesn’t see its name, but those who gave you your own link may." else "Whoever opens the link doesn’t see its name.")
        button_ [class_ "main"] "Create link"
  where
    offered = shareable view scope
    subject = case scope of
        LinkToCollection -> TheCollection
        LinkToArticle _ -> TheArticle
    notes = withoutReading subject offered
    reading = checked_ : describedBy ["without-reading" | not (null notes)]
    deadline = viewExpiresAt view

ownDeadline :: UTCTime -> Html ()
ownDeadline deadline = "Your own link expires on " <> toHtml (renderDeadline deadline) <> ", and the new one no later."

-- | The form of the owner for a link that takes the place of the owner link on a device.
deviceForm :: Text -> Html ()
deviceForm action = do
    p_ "Use the new link on your phone or computer instead of the link with which you opened this page. That one allows everything and never expires, so keep it in a safe place."
    p_ "Whoever has the new link can read, add, change, and delete all articles until it expires."
    linkForm action LinkToCollection $ do
        input_ [type_ "hidden", name_ "permission", value_ (permissionNames (Set.fromList [minBound .. maxBound] `Set.difference` aboutLinks))]
        checkbox [] aboutLinks "Let the device create further links, which can’t do more than its own"
        daysField 90 []
        nameField "Phone" []
        button_ [class_ "main"] "Create link for a device"

linkForm :: Text -> LinkScope -> Html () -> Html ()
linkForm action scope fields = form_ [method_ "post", action_ action] $ do
    input_ [type_ "hidden", name_ "scope", value_ (scopeName scope)]
    fields

------------------------------------------------------------------------
-- Fields
------------------------------------------------------------------------

checkbox :: [Attribute] -> Permissions -> Text -> Html ()
checkbox attributes permissions text = label_ [class_ "choice"] $ do
    input_ ([type_ "checkbox", name_ "permission", value_ (permissionNames permissions)] <> attributes)
    " " <> toHtml text

permissionNames :: Permissions -> Text
permissionNames = Text.unwords . map permissionName . Set.toList

-- | The lifetime, whose limits are those of 'Eselsohr.Link.mkLifetime', so a browser doesn’t send any other.
daysField :: Int -> [Text] -> Html ()
daysField days context = label_ $ do
    "Days until the link expires "
    input_ ([type_ "number", name_ "days", value_ (Text.show days), min_ "1", max_ "36500", required_ ""] <> describedBy context)

-- | The name of the link, which is limited to 100 characters.
nameField :: Text -> [Text] -> Html ()
nameField example context = label_ $ do
    "Name, such as “" <> toHtml example <> "” (optional) "
    input_ ([type_ "text", name_ "name", lang_ "", dir_ "auto", maxlength_ "100", autocomplete_ "off"] <> describedBy context)
