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
-}
module Eselsohr.Web.LinksPage (renderLinksPage) where

import Control.Monad (when)
import Data.ByteString.Lazy (LazyByteString)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Tree (Tree (..))
import Eselsohr.Article (renderTitle)
import Eselsohr.Id (renderCapabilityId)
import Eselsohr.Link (renderLinkName)
import Eselsohr.Store (LinkList (..), LinkTarget (..), ListedLink (..))
import Eselsohr.Web.Html (document)
import Eselsohr.Web.LinkPage (permitted)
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

-- | The page with this number for the presented bearer.
renderLinksPage :: Text -> Int -> LinkList -> LazyByteString
renderLinksPage presented requested (LinkList now trees) = renderBS . document title heading $ do
    if null listed
        then p_ "No created links."
        else do
            p_ "These links were created with your link, or with one of the links in this list. Each link depends on the one it was created with, and ends no later."
            ul_ (mapM_ (linkItem now place) (take pageSize (drop first listed)))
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

    indexes = Map.fromList (zip [linkId link | Entry link _ _ <- listed] [0 ..])
    place link = foldMap (linksAddress presented . pageAt) (Map.lookup (linkId link) indexes) <> fragment link

-- | The number of the page that contains the link at this index.
pageAt :: Int -> Int
pageAt index = index `div` pageSize + 1

-- | A listed link, with the places of the others.
linkItem :: UTCTime -> (ListedLink -> Text) -> Entry -> Html ()
linkItem now place (Entry link parent below) = li_ [id_ (renderCapabilityId (linkId link))] $ do
    h2_ (maybe [class_ "quiet"] (const (nameAttributes link)) (linkName link)) (nameText link)
    subject <- case linkTarget link of
        EveryArticle -> TheCollection <$ p_ "Link to the collection"
        SingleArticle Nothing -> TheArticle <$ p_ "Link to one article"
        SingleArticle (Just title) -> TheArticle <$ (p_ "Link to one article:" *> p_ [lang_ "", dir_ "auto"] (strong_ (toHtml (renderTitle title))))
    permitted (if linkExpiresAt link <= now then "Whoever had the link could" else "Whoever has the link can") subject (linkPermissions link)
    p_ [class_ "quiet"] ("It " <> toHtml (expiration now (linkExpiresAt link)) <> ".")
    mapM_ createdWith parent
    when (below > 0) (p_ [class_ "quiet"] (toHtml (if below == 1 then "1 link depends on it." else Text.show below <> " links depend on it.")))
  where
    createdWith other = do
        p_ [class_ "quiet"] "It was created with:"
        p_ (a_ (href_ (place other) : nameAttributes other) (nameText other))

nameText :: ListedLink -> Html ()
nameText = maybe "Link without a name" (toHtml . renderLinkName) . linkName

-- | A name that a holder wrote has an unknown language and direction.
nameAttributes :: ListedLink -> [Attribute]
nameAttributes link = maybe [] (const [lang_ "", dir_ "auto"]) (linkName link)
