{- |
Module      : Eselsohr.Web.LinksPage
Description : The page that lists the links below the presented one

'renderLinksPage' shows the t'LinkList' that the Store returned for the presented bearer, and nothing about the presented link itself.
Each entry has the name of its link, what the link is about, what it permits, in the words of the page that showed it when it was new, when it expires, and how many links depend on it, which are those below it.
The title of an article appears only if the Store returned it, which it does for a holder who may read this article.
Names and titles can come from another person, so a title looks different from the sentences of the page, and the heading of a link without a name different from a name that says the same.

The page lists the trees in one sequence, each link before those created with it, and a deeper link names the one it was created with.

A page has 50 links, and a number after the last page selects the last one.
The reference to another link leads to its entry, which can be on an earlier page.
Nobody records the language or the direction of a name, so every element that shows one declares both as unknown, and has a block of its own, like a title in "Eselsohr.Web.Page".

A grant that may revoke links, as 'mayRevokeLinks' decides, sees a folded form at each link, which posts its identifier to the address of the list.
Its checkbox says how many links end, and makes the browser ask for a confirmation, which the server never receives.
The controls of the form refer to the name, because their own text is the same at each link, and at a link without a name to the deadline too.
The query of its action is the page, and its fragment the link at which the holder continues: the next one that remains, or the previous one if there is none.
'linksAddress' is also the target of the redirect, to which the browser adds this fragment.
-}
module Eselsohr.Web.LinksPage
    ( renderLinksPage
    , linksAddress
    ) where

import Control.Monad (when, zipWithM_)
import Data.ByteString.Lazy (LazyByteString)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Tree (Tree (..))
import Eselsohr.Article (renderTitle)
import Eselsohr.Id (renderCapabilityId)
import Eselsohr.Link (renderLinkName)
import Eselsohr.Store (GrantView, LinkList (..), LinkTarget (..), ListedLink (..))
import Eselsohr.Web.Html (document)
import Eselsohr.Web.LinkPage (permitted)
import Eselsohr.Web.Page (describedBy, mayRevokeLinks)
import Eselsohr.Web.Wording (Subject (..), expiration)
import Lucid
import Lucid.Base (makeAttribute)

-- | A listed link with the one it was created with, if this is listed too, and the number of links below it.
data Entry = Entry ListedLink (Maybe ListedLink) Int

-- | The links of all trees, each before those below it.
entries :: [Tree ListedLink] -> [Entry]
entries = concatMap (below Nothing)
  where
    below parent (Node link children) =
        let inner = concatMap (below (Just link)) children
         in Entry link parent (length inner) : inner

pageSize :: Int
pageSize = 50

-- | The path and query of a page of the list.
linksAddress :: Text -> Int -> Text
linksAddress presented page = "/b/" <> presented <> "/links" <> (if page > 1 then "?page=" <> Text.show page else "")

fragment :: ListedLink -> Text
fragment link = "#" <> renderCapabilityId (linkId link)

-- | The page with this number for the presented bearer and its grant.
renderLinksPage :: Text -> Int -> GrantView -> LinkList -> LazyByteString
renderLinksPage presented requested view (LinkList now trees) = renderBS . document title heading $ do
    if null listed
        then p_ "No created links."
        else do
            p_ "These links were created with your link, or with one of the links in this list. Each link depends on the one it was created with, and ends no later."
            when mayRevoke (p_ "A revoked link stops working at once, and so do all links that depend on it. Nothing can take back what someone has already read or copied.")
            ul_ (zipWithM_ item [first ..] (take pageSize (drop first listed)))
    when (pages > 1) . nav_ [class_ "pages", makeAttribute "aria-label" "Pages"] $ do
        when (page > 1) (a_ [href_ (linksAddress presented (page - 1)), rel_ "prev"] "Previous")
        span_ (toHtml position)
        when (page < pages) (a_ [href_ (linksAddress presented (page + 1)), rel_ "next"] "Next")
    nav_ (a_ [href_ ("/b/" <> presented)] "Back to your page")
  where
    listed = entries trees
    pages = max 1 (pageAt (length listed - 1))
    page = max 1 (min pages requested)
    first = pageSize * (page - 1)
    position = "Page " <> Text.show page <> " of " <> Text.show pages
    heading = "Created links"
    title = heading <> (if pages > 1 then ", " <> Text.toLower position else "")
    mayRevoke = mayRevokeLinks view

    indexes = Map.fromList (zip [linkId link | Entry link _ _ <- listed] [0 ..])
    place link = foldMap (linksAddress presented . pageAt) (Map.lookup (linkId link) indexes) <> fragment link

    item index entry@(Entry _ _ below) = linkItem now place (if mayRevoke then Just (afterRevocation index below) else Nothing) ("link-" <> Text.show (index - first)) entry
    -- The links after the revoked ones move up to the place of the first of these.
    afterRevocation index below = case drop (index + below + 1) listed of
        Entry next _ _ : _ -> linksAddress presented (pageAt index) <> fragment next
        [] -> case drop (index - 1) listed of
            Entry previous _ _ : _ | index > 0 -> linksAddress presented (pageAt (index - 1)) <> fragment previous
            _ -> linksAddress presented 1

-- | The number of the page that contains the link at this index.
pageAt :: Int -> Int
pageAt index = index `div` pageSize + 1

-- | A listed link with the places of others and, if the holder may revoke it, the target of this form; its name gets the given identifier.
linkItem :: UTCTime -> (ListedLink -> Text) -> Maybe Text -> Text -> Entry -> Html ()
linkItem now place revocation heading (Entry link parent below) = li_ [id_ (renderCapabilityId (linkId link))] $ do
    h2_ (id_ heading : maybe [class_ "quiet"] (const (nameAttributes link)) (linkName link)) (nameText link)
    subject <- case linkTarget link of
        EveryArticle -> TheCollection <$ p_ "Link to the collection"
        SingleArticle Nothing -> TheArticle <$ p_ "Link to one article"
        SingleArticle (Just title) -> TheArticle <$ (p_ "Link to one article:" *> p_ [lang_ "", dir_ "auto"] (strong_ (toHtml (renderTitle title))))
    permitted (if linkExpiresAt link <= now then "Whoever had the link could" else "Whoever has the link can") subject (linkPermissions link)
    p_ (class_ "quiet" : [id_ deadline | nameless]) ("It " <> toHtml (expiration now (linkExpiresAt link)) <> ".")
    mapM_ createdWith parent
    when (below > 0) (p_ [class_ "quiet"] (toHtml (if below == 1 then "1 link depends on it." else Text.show below <> " links depend on it.")))
    mapM_ revokeForm revocation
  where
    createdWith other = do
        p_ [class_ "quiet"] "It was created with:"
        p_ (a_ (href_ (place other) : nameAttributes other) (nameText other))
    revokeForm target = details_ $ do
        summary_ described "Revoke"
        form_ [class_ "delete", method_ "post", action_ target] $ do
            input_ [type_ "hidden", name_ "link", value_ (renderCapabilityId (linkId link))]
            label_ $ do
                input_ ([type_ "checkbox", required_ ""] <> described)
                toHtml (" Permanently revoke this link" <> others)
            button_ described "Revoke"
    nameless = isNothing (linkName link)
    deadline = heading <> "-end"
    described = describedBy (heading : [deadline | nameless])
    others = case below of
        0 -> ""
        1 -> " and the one that depends on it"
        _ -> " and the " <> Text.show below <> " that depend on it"

nameText :: ListedLink -> Html ()
nameText = maybe "Link without a name" (toHtml . renderLinkName) . linkName

-- | A name that a holder wrote has an unknown language and direction.
nameAttributes :: ListedLink -> [Attribute]
nameAttributes link = maybe [] (const [lang_ "", dir_ "auto"]) (linkName link)
