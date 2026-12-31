{- |
Module      : Eselsohr.Web.LinksPage
Description : The page that lists the links below the presented one

'renderLinksPage' lists the links of all trees in one sequence, each before those created with it, and a deeper link names the one it was created with.
The title of an article appears only if the Store returned it, which it does for a holder who may read this article.
Names and titles can come from another person, so a title looks different from the sentences of the page, and the heading of a link without a name different from a name that says the same.
Every name has a block of its own, like a title in "Eselsohr.Web.ArticleItems".
What to do about a one-time link that was opened stands at this link, where a sender looks for it once the recipient has reported a link that doesn’t work.
What to do about a lost address stands above the list, where its owner looks for it.

The checkbox of a revocation says how many links end, and only the browser asks for this confirmation.
The controls refer to the name, because their own text is the same at each link.
At a link without a name, they also refer to the deadline, because another person can give a link a name that says the same.
If the list contains another link with the same name, or another one without a name, a sentence says how old the link is among them, and the controls refer to it too.

After a revocation, a notice stands where the link was, so the holder sees at once what happened and continues there.
The address of the action contains what this notice needs, and its fragment the identifier of the link, which the browser adds to the target of the redirect.
A holder can also open this address after a revocation that failed, so the notice appears only if the link is gone, and otherwise the fragment selects the link itself.
-}
module Eselsohr.Web.LinksPage (renderLinksPage) where

import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import Data.ByteString.Lazy (LazyByteString)
import Data.List (findIndex)
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Traversable (mapAccumL)
import Data.Tree (Tree (..))
import Eselsohr.Article (renderTitle)
import Eselsohr.Capability (OneTime (..))
import Eselsohr.Id (CapabilityId, renderCapabilityId)
import Eselsohr.Link (LinkName, renderLinkName)
import Eselsohr.Store (GrantSummary, LinkList (..), LinkTarget (..), ListedLink (..))
import Eselsohr.Web.Address (linksAddress)
import Eselsohr.Web.Html (backLink, describedBy, document, hiddenField, isolated, pageLinks, pageTitle, unknownLanguage)
import Eselsohr.Web.NewLinkPage (permitted)
import Eselsohr.Web.Offer (Subject (..), mayRevokeLinks)
import Eselsohr.Web.Route (bearerPath)
import Eselsohr.Web.View (Revoked (..))
import Eselsohr.Web.Wording (counted, expiration)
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

-- | After a revocation, the page is the one with its place, and otherwise a number after the last page selects the last one.
renderLinksPage :: Text -> Int -> Maybe Revoked -> GrantSummary -> LinkList -> LazyByteString
renderLinksPage bearer requested revoked grant (LinkList now trees) = renderBS . document (pageTitle heading page pages) heading $ do
    unless (null listed) $ do
        when (any isNested listed) (p_ "These links were created with your link, or with one of the links in this list. Each link depends on the one it was created with, and ends no later.")
        when mayRevoke (p_ "A revoked link stops working at once, and so do all links that depend on it. Nothing can take back what someone has already read or copied.")
        p_ ("Eselsohr can’t show the address of a link again. If it was lost, " <> replaceLink mayRevoke)
    unless (null shown && null notice) (ul_ (sequence_ (before <> notice <> after)))
    when (null listed) (p_ "No created links.")
    pageLinks "Previous" "Next" (linksAddress bearer Nothing) page pages
    backLink (bearerPath bearer)
  where
    listed = entries trees
    pages = max 1 (pageAt (length listed - 1))
    page = maybe (max 1 (min pages requested)) pageAt place
    first = pageSize * (page - 1)
    shown = take pageSize (drop first listed)
    links = [link | Entry (_, link) _ _ <- listed]
    heading = "Created links"
    mayRevoke = mayRevokeLinks grant
    isNested (Entry _ parent _) = isJust parent

    address index link = linksAddress bearer Nothing (pageAt index) <> "#" <> renderCapabilityId (linkId link)

    item entry@(Entry (index, link) _ below) = linkItem now address (if mayRevoke then Just (afterRevocation index link below) else Nothing) ("link-" <> Text.show (index - first)) (rankAmong links link) entry
    -- The links after the revoked ones move up to the place of the first of these.
    afterRevocation index link below = linksAddress bearer (Just (Revoked (linkId link) (linkName link) next)) (pageAt index) <> "#" <> renderCapabilityId (linkId link)
      where
        next = listToMaybe [linkId other | Entry (_, other) _ _ <- drop (index + below + 1) listed]

    -- The link itself if the revocation failed, or the one that followed it.
    place = revoked >>= \(Revoked link _ next) -> indexOf link <|> (indexOf =<< next)
    indexOf identifier = findIndex ((== identifier) . linkId) links
    (before, after) = splitAt (maybe pageSize (subtract first) place) (map item shown)
    notice = [revokedNotice link name (length (filter ((== name) . linkName) links)) | Just (Revoked link name _) <- [revoked], isNothing (indexOf link)]

pageAt :: Int -> Int
pageAt index = index `div` pageSize + 1

-- | How many of these links have the name of the given one, or also none, and how many of them are newer, unless it is the only one.
rankAmong :: [ListedLink] -> ListedLink -> Maybe (Int, Int)
rankAmong links link = if total > 1 then Just (newer, total) else Nothing
  where
    ranks = [linkRank other | other <- links, linkName other == linkName link]
    total = length ranks
    newer = length (filter (< linkRank link) ranks)

-- | The notice about a revoked link with its name, if it had one, and the number of those that the list still contains with the same one.
revokedNotice :: CapabilityId -> Maybe LinkName -> Int -> Html ()
revokedNotice link name others = li_ [class_ "notice", id_ (renderCapabilityId link)] $ do
    "The link " <> maybe "without a name" (\known -> isolated ("“" <> renderLinkName known <> "”")) name <> " was revoked and no longer works."
    when (others > 0) (" " <> (if others == 1 then "Another link " <> alike <> " remains." else toHtml (Text.show others) <> " other links " <> alike <> " remain."))
  where
    alike = withSameName name

withSameName :: Maybe LinkName -> Html ()
withSameName = maybe "without a name" (const "with the same name")

-- | What to do about a link that the right person can’t use, for a holder who may revoke it and for the others.
replaceLink :: Bool -> Html ()
replaceLink mayRevoke = (if mayRevoke then "revoke the link" else "ask the owner of the collection to revoke the link") <> " and create another one."

-- | A listed link with the addresses of others and, if the holder may revoke it, the action of the form for this.
linkItem :: UTCTime -> (Int -> ListedLink -> Text) -> Maybe Text -> Text -> Maybe (Int, Int) -> Entry -> Html ()
linkItem now address revocation heading rank (Entry (_, link) parent below) = li_ [id_ (renderCapabilityId (linkId link))] $ do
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
    mapM_ (p_ [id_ age] . comparison) rank
    mapM_ createdWith parent
    when (below > 0) (p_ [class_ "quiet"] (toHtml (counted below "link" <> (if below == 1 then " depends on it." else " depend on it."))))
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
    remedy = " If this wasn’t the person it was meant for, or the new address was lost, " <> replaceLink (isJust revocation)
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
    comparison (newer, total)
        | newer == 0 = "It is the newest of " <> alike <> "."
        | newer == total - 1 = "It is the oldest of " <> alike <> "."
        | otherwise = "It is number " <> toHtml (Text.show (newer + 1)) <> " of " <> alike <> ", counted from the newest."
      where
        alike = toHtml (Text.show total) <> " links " <> withSameName (linkName link)
    nameless = isNothing (linkName link)
    deadline = heading <> "-end"
    age = heading <> "-age"
    described = describedBy (heading : [deadline | nameless] <> [age | isJust rank])
    others = case below of
        0 -> ""
        1 -> " and the one that depends on it"
        _ -> " and the " <> Text.show below <> " that depend on it"

nameText :: ListedLink -> Html ()
nameText = maybe "Link without a name" (toHtml . renderLinkName) . linkName

nameAttributes :: ListedLink -> [Attribute]
nameAttributes link = maybe [] (const unknownLanguage) (linkName link)
