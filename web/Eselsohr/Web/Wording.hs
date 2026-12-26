{- |
Module      : Eselsohr.Web.Wording
Description : The words for what a link permits, how much it can still add, and when it expires

All pages use the same words, so that a holder recognizes on one what another one offered, and the words are for people who don’t know the names of the permissions.

'permissionTexts' completes the sentence “Whoever has the link can”, because a link works for everyone who has it, or for a one-time link “Whoever opens the link can”.
Its texts say what surprises readers of other applications: a link to the collection also reaches the articles of the future, and the read state is the same for everyone.
The three permissions about links share one text, because the last two only reach links that the holder of the link creates.
Each text names what it is about, because any of them can be the first of a list.
They say how many limited additions are left, with “at most”, because the collection can be full.

'expiration' names the time left beside the deadline in UTC, which most holders would have to convert.
It rounds this time down, because a link that ends earlier than announced is worse than one that lasts longer.
-}
module Eselsohr.Web.Wording
    ( permissionTexts
    , withoutReading
    , additionsLeft
    , expiration
    ) where

import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, formatTime)
import Eselsohr.Capability (Permission (..), Permissions)
import Eselsohr.Web.Offer (Subject (..), aboutLinks, effective)
import Numeric.Natural (Natural)

-- | The texts for the effective ones of these permissions, each with those that it stands for, in a link that has them all and maybe a limit of additions.
permissionTexts :: Subject -> Maybe Natural -> Permissions -> [(Permissions, Text)]
permissionTexts subject additions permissions = [(named, text) | (group, text) <- texts, let named = Set.intersection group (effective subject additions permissions), not (Set.null named)]
  where
    only = Set.singleton
    texts = case subject of
        TheCollection ->
            [ (only ReadArticles, "read all articles with their tags, also those added later")
            , (only AddArticles, maybe "add articles" limited additions)
            , (only ChangeReadState, "mark articles as read or unread, for everyone")
            , (only ChangeTitles, "change titles")
            , (only ChangeTags, "change tags")
            , (only DeleteArticles, "delete articles permanently")
            , (aboutLinks, "create further links, which can’t " <> (if isJust additions then "add articles or " else "") <> "do more than this one")
            ]
        TheArticle ->
            [ (only ReadArticles, "read the article and its tags")
            , (only ChangeReadState, "mark the article as read or unread, for everyone")
            , (only ChangeTitles, "change the title of the article")
            , (only ChangeTags, "change the tags of the article")
            , (only DeleteArticles, "delete the article permanently")
            , (aboutLinks, "create further links to the article, which can’t do more than this one")
            ]
    limited = \case
        0 -> "add no more articles"
        number -> addAtMost number

-- | What the other permissions among these allow without ReadArticles in such a link, one sentence for each restriction.
withoutReading :: Subject -> Maybe Natural -> Permissions -> [Text]
withoutReading subject additions permissions = case subject of
    TheCollection ->
        needed "mark articles as read" "change titles" "change tags"
            <> ["Deleting works without reading, for articles known from another link." | DeleteArticles `Set.member` permissions]
            <> ["An article counts too if the collection already contains its URL." | isJust additions]
    TheArticle -> needed "mark the article as read" "change its title" "change its tags"
  where
    needed state title tags = case [verb | (permission, verb) <- [(ChangeReadState, state), (ChangeTitles, title), (ChangeTags, tags)], permission `Set.member` permissions] of
        [] -> []
        verbs -> ["To " <> alternatives verbs <> ", the link also has to allow reading."]
    alternatives = \case
        [one, other] -> one <> " or " <> other
        [one, other, last'] -> one <> ", " <> other <> ", or " <> last'
        verbs -> Text.concat verbs

-- | How many articles the presented link can still add.
additionsLeft :: Natural -> Text
additionsLeft = \case
    0 -> "This link can’t add any more articles."
    number -> "This link can " <> addAtMost number <> "."

addAtMost :: Natural -> Text
addAtMost number = "add at most " <> Text.show number <> (if number == 1 then " more article" else " more articles")

-- | When a link with this deadline expires, or that it has expired, as of the time that comes first.
expiration :: UTCTime -> UTCTime -> Text
expiration now deadline
    | now < deadline = "expires in " <> timeLeft <> ", on " <> date
    | otherwise = "expired on " <> date
  where
    date = Text.pack (formatTime defaultTimeLocale "%Y-%m-%d at %H:%M UTC" deadline)
    minutes = floor (diffUTCTime deadline now / 60) :: Integer
    timeLeft
        | minutes >= 24 * 60 = counted (minutes `div` (24 * 60)) "day"
        | minutes >= 60 = counted (minutes `div` 60) "hour"
        | minutes >= 1 = counted minutes "minute"
        | otherwise = "less than a minute"
    counted number unit = Text.show number <> " " <> unit <> (if number == 1 then "" else "s")
