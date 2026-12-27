{- |
Module      : Eselsohr.Web.LinksPage
Description : The page that lists the links below the presented one

'renderLinksPage' lists the links of all trees in one sequence, each before those created with it, and a deeper link names the one it was created with.
The title of an article appears only if the Store returned it, which it does for a holder who may read this article.
Names and titles can come from another person, so a title looks different from the sentences of the page, and the heading of a link without a name different from a name that says the same.
Every name has a block of its own, like a title in "Eselsohr.Web.Page".
What to do about a one-time link that was opened stands at this link, where a sender looks for it once the recipient has reported a link that doesn’t work.

The checkbox of a revocation says how many links end, and only the browser asks for this confirmation.
The controls refer to the name, because their own text is the same at each link, and at a link without a name to the deadline too.
The fragment of the action is the link at which the holder continues, the next one that remains, or the previous one if there is none, and the browser adds it to the target of the redirect.
-}
module Eselsohr.Web.LinksPage
    ( renderLinksPage
    , linksAddress
    ) where

import Control.Monad (when)
import Data.ByteString.Lazy (LazyByteString)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Traversable (mapAccumL)
import Data.Tree (Tree (..))
import Eselsohr.Article (renderTitle)
import Eselsohr.Capability (OneTime (..))
import Eselsohr.Id (renderCapabilityId)
import Eselsohr.Link (renderLinkName)
import Eselsohr.Store (GrantSummary, LinkList (..), LinkTarget (..), ListedLink (..))
import Eselsohr.Web.Html (backLink, describedBy, document, hiddenField, pageLinks, pageTitle, unknownLanguage)
import Eselsohr.Web.LinkPage (permitted)
import Eselsohr.Web.Offer (Subject (..), mayRevokeLinks)
import Eselsohr.Web.Wording (expiration)
import Lucid

-- | A link and its place in the whole list.
type Placed = (Int, ListedLink)

-- | A listed link with the one it was created with, if this is listed too, and the number of links below it.
data Entry = Entry Placed (Maybe Placed) Int

entries :: [Tree ListedLink] -> [Entry]
entries trees = concatMap (below Nothing) placed
  where
    (_, placed) = mapAccumL (mapAccumL (\index link -> (index + 1, (index, link)))) 0 trees
    below parent (Node link children) =
        let inner = concatMap (below (Just link)) children
         in Entry link parent (length inner) : inner

pageSize :: Int
pageSize = 50

linksAddress :: Text -> Int -> Text
linksAddress bearer page = "/b/" <> bearer <> "/links" <> (if page > 1 then "?page=" <> Text.show page else "")

-- | A number after the last page selects the last one.
renderLinksPage :: Text -> Int -> GrantSummary -> LinkList -> LazyByteString
renderLinksPage bearer requested grant (LinkList now trees) = renderBS . document (pageTitle heading page pages) heading $ do
    if null listed
        then p_ "No created links."
        else do
            p_ "These links were created with your link, or with one of the links in this list. Each link depends on the one it was created with, and ends no later."
            when mayRevoke (p_ "A revoked link stops working at once, and so do all links that depend on it. Nothing can take back what someone has already read or copied.")
            ul_ (mapM_ item (take pageSize (drop first listed)))
    pageLinks "Previous" "Next" (linksAddress bearer) page pages
    backLink ("/b/" <> bearer)
  where
    listed = entries trees
    pages = max 1 (pageAt (length listed - 1))
    page = max 1 (min pages requested)
    first = pageSize * (page - 1)
    heading = "Created links"
    mayRevoke = mayRevokeLinks grant

    address index link = linksAddress bearer (pageAt index) <> "#" <> renderCapabilityId (linkId link)

    item entry@(Entry (index, _) _ below) = linkItem now address (if mayRevoke then Just (afterRevocation index below) else Nothing) ("link-" <> Text.show (index - first)) entry
    -- The links after the revoked ones move up to the place of the first of these.
    afterRevocation index below
        | Entry (_, next) _ _ : _ <- drop (index + below + 1) listed = address index next
        | Entry (_, previous) _ _ : _ <- drop (index - 1) (take index listed) = address (index - 1) previous
        | otherwise = linksAddress bearer 1

pageAt :: Int -> Int
pageAt index = index `div` pageSize + 1

-- | A listed link with the addresses of others and, if the holder may revoke it, the action of the form for this.
linkItem :: UTCTime -> (Int -> ListedLink -> Text) -> Maybe Text -> Text -> Entry -> Html ()
linkItem now address revocation heading (Entry (_, link) parent below) = li_ [id_ (renderCapabilityId (linkId link))] $ do
    h2_ (id_ heading : maybe [class_ "quiet"] (const (nameAttributes link)) (linkName link)) (nameText link)
    case linkTarget link of
        EveryArticle -> p_ (kind <> " to the collection")
        SingleArticle Nothing -> p_ (kind <> " to one article")
        SingleArticle (Just title) -> do
            p_ (kind <> " to one article:")
            p_ unknownLanguage (strong_ (toHtml (renderTitle title)))
    mapM_ (p_ . opening) (linkOneTime link)
    permitted whoever subject (linkAdditionsLeft link) (linkPermissions link)
    p_ (class_ "quiet" : [id_ deadline | nameless]) ("It " <> toHtml (expiration now (linkExpiresAt link)) <> ".")
    mapM_ createdWith parent
    when (below > 0) (p_ [class_ "quiet"] (toHtml (if below == 1 then "1 link depends on it." else Text.show below <> " links depend on it.")))
    mapM_ revokeForm revocation
  where
    expired = linkExpiresAt link <= now
    subject = case linkTarget link of
        EveryArticle -> TheCollection
        SingleArticle _ -> TheArticle
    kind = if isJust (linkOneTime link) then "One-time link" else "Link"
    opening = \case
        Unopened -> if expired then "Nobody opened the link." else "Nobody has opened the link yet."
        Opened -> "Someone opened the link and got a new address, and the one that was sent stopped working." <> (if expired then "" else remedy)
    remedy = " If this wasn’t the person it was meant for, or the new address was lost, " <> (if isJust revocation then "revoke the link" else "ask the owner of the collection to revoke the link") <> " and create another one."
    whoever = case linkOneTime link of
        Nothing -> if expired then "Whoever had the link could" else "Whoever has the link can"
        Just Unopened -> if expired then "The link would have let whoever opened it" else "Whoever opens the link can"
        Just Opened -> if expired then "Whoever had the new address could" else "Whoever has the new address can"
    createdWith (index, other) = do
        p_ [class_ "quiet"] "It was created with:"
        p_ (a_ (href_ (address index other) : nameAttributes other) (nameText other))
    revokeForm target = details_ $ do
        summary_ described "Revoke"
        form_ [class_ "delete", method_ "post", action_ target] $ do
            hiddenField "link" (renderCapabilityId (linkId link))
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

nameAttributes :: ListedLink -> [Attribute]
nameAttributes link = maybe [] (const unknownLanguage) (linkName link)
