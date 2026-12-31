{- |
Module      : Eselsohr.Web.Wording
Description : The words for what a link permits, how much it can still add, when it expires, and for numbers of things

All pages use the same words, so that a holder recognizes on one what another one offered, and the words are for people who don’t know the names of the permissions.

'permissionTexts' completes the sentence “Whoever has the link can”, because a link works for everyone who has it, or for a one-time link “Whoever opens the link can”.
Its texts say what surprises readers of other applications: a link to the collection also reaches the articles of the future, and the read state is the same for everyone.
The three permissions about links share one text, because the last two only reach links that the holder of the link creates.
Each text names what it is about, because any of them can be the first of a list.
They say how many limited additions are left, with “at most”, because the collection can be full.

'expiration' names the time left beside the deadline in UTC, which most holders would have to convert.
This time is an upper limit, so that a link for seven days still says so a moment after its creation.
-}
module Eselsohr.Web.Wording
    ( permissionTexts
    , withoutReading
    , additionsLeft
    , expiration
    , renderTime
    , counted
    ) where

import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, formatTime)
import Eselsohr.Capability (Permission (..), Permissions)
import Eselsohr.Web.Offer (Subject (..), aboutLinks, useful)
import Numeric.Natural (Natural)

-- | The texts for the useful ones of these permissions, each with those that it stands for, in a link that has them all and maybe a limit of additions.
permissionTexts :: Subject -> Maybe Natural -> Permissions -> [(Permissions, Text)]
permissionTexts subject additions permissions = [(named, text) | (group, text) <- texts, let named = Set.intersection group (useful subject additions permissions), not (Set.null named)]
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
            <> ["Without reading, deleting only works for articles that someone knows from another link." | DeleteArticles `Set.member` permissions]
            <> ["Adding an article that the collection already contains counts too." | maybe False (> 0) additions]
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
addAtMost number = "add at most " <> counted number "more article"

-- | When a link with this deadline expires, or that it has expired, as of the time that comes first.
expiration :: UTCTime -> UTCTime -> Text
expiration now deadline
    | now < deadline = "expires within " <> timeLeft <> ", on " <> date
    | otherwise = "expired on " <> date
  where
    date = renderTime deadline
    left = diffUTCTime deadline now
    timeLeft
        | left > 2 * day = inUnits day "day"
        | left > 2 * hour = inUnits hour "hour"
        | left > minute = inUnits minute "minute"
        | otherwise = "a minute"
    inUnits size = counted (ceiling (left / size) :: Integer)
    day = 24 * hour
    hour = 60 * minute
    minute = 60

renderTime :: UTCTime -> Text
renderTime = Text.pack . formatTime defaultTimeLocale "%Y-%m-%d at %H:%M UTC"

-- | A number and a noun, such as “no articles” or “1 article”.
counted :: (Integral number, Show number) => number -> Text -> Text
counted number noun = (if number == 0 then "no" else Text.show number) <> " " <> noun <> (if number == 1 then "" else "s")
