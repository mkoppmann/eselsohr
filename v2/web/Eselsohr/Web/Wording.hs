{- |
Module      : Eselsohr.Web.Wording
Description : The words for what a link permits and when it expires

All pages use the same words, so that a holder recognizes on one what another one offered, and the words are for people who don’t know the names of the permissions.

'permissionTexts' completes the sentence “Whoever has the link can”, because a link works for everyone who has it.
Its texts say what surprises readers of other applications: a link to the collection also reaches the articles of the future, and the read state is the same for everyone.
The three permissions about links share one text, because the last two only reach links that the holder of the link creates.
Each text names what it is about, because any of them can be the first of a list.

'expiration' names the time left beside the deadline in UTC, which most holders would have to convert.
It rounds this time down, because a link that ends earlier than announced is worse than one that lasts longer.
-}
module Eselsohr.Web.Wording
    ( Subject (..)
    , subjectOf
    , effective
    , aboutLinks
    , permissionTexts
    , withoutReading
    , expiration
    ) where

import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, formatTime)
import Eselsohr.Capability (Permission (..), Permissions)
import Eselsohr.Link (LinkScope (..))

-- | What a link is about.
data Subject = TheCollection | TheArticle
    deriving stock (Eq, Show)

subjectOf :: LinkScope -> Subject
subjectOf = \case
    LinkToCollection -> TheCollection
    LinkToArticle _ -> TheArticle

{- | The permissions among these that allow something in a link that has them all.
'mayIssueLinks' uses this function too, so changing it also changes who is denied.
If only the permissions about links remain, there are none, because the further links would do nothing either.
DeleteArticles always stays, because a request with an identifier from another link succeeds without ReadArticles.
-}
effective :: Subject -> Permissions -> Permissions
effective subject permissions
    | remaining `Set.isSubsetOf` aboutLinks = Set.empty
    | otherwise = remaining
  where
    remaining = Set.filter allowsSomething permissions
    allowsSomething permission
        | permission == AddArticles = subject == TheCollection
        | permission `Set.member` changes = ReadArticles `Set.member` permissions
        | otherwise = True

aboutLinks :: Permissions
aboutLinks = Set.fromList [Delegate, InspectLinks, RevokeLinks]

changes :: Permissions
changes = Set.fromList [ChangeTitles, ChangeTags, ChangeReadState]

-- | The texts for the effective ones of these permissions, each with those that it stands for.
permissionTexts :: Subject -> Permissions -> [(Permissions, Text)]
permissionTexts subject permissions = [(named, text) | (group, text) <- texts, let named = Set.intersection group (effective subject permissions), not (Set.null named)]
  where
    only = Set.singleton
    texts = case subject of
        TheCollection ->
            [ (only ReadArticles, "read all articles with their tags, also those added later")
            , (only AddArticles, "add articles")
            , (only ChangeReadState, "mark articles as read or unread, for everyone")
            , (only ChangeTitles, "change titles")
            , (only ChangeTags, "change tags")
            , (only DeleteArticles, "delete articles permanently")
            , (aboutLinks, "create further links, which can’t do more than this one")
            ]
        TheArticle ->
            [ (only ReadArticles, "read the article and its tags")
            , (only ChangeReadState, "mark the article as read or unread, for everyone")
            , (only ChangeTitles, "change the title of the article")
            , (only ChangeTags, "change the tags of the article")
            , (only DeleteArticles, "delete the article permanently")
            , (aboutLinks, "create further links to the article, which can’t do more than this one")
            ]

-- | What the other permissions among these allow without ReadArticles, one sentence for each limit.
withoutReading :: Subject -> Permissions -> [Text]
withoutReading subject permissions = case subject of
    TheCollection ->
        needed "mark articles as read" "change titles" "change tags"
            <> ["Deleting works without reading, for articles known from another link." | DeleteArticles `Set.member` permissions]
    TheArticle -> needed "mark the article as read" "change its title" "change its tags"
  where
    needed state title tags = case [verb | (permission, verb) <- [(ChangeReadState, state), (ChangeTitles, title), (ChangeTags, tags)], permission `Set.member` permissions] of
        [] -> []
        verbs -> ["To " <> alternatives verbs <> ", the link also has to allow reading."]
    alternatives = \case
        [one, other] -> one <> " or " <> other
        [one, other, last'] -> one <> ", " <> other <> ", or " <> last'
        verbs -> Text.concat verbs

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
