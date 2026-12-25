{- |
Module      : Eselsohr.Web.Wording
Description : The words for what a link permits

All pages that tell a holder what a link permits use the same words, so that the holder recognizes on one page what another one offered.
The words are for people who don’t know the names of the permissions.
They depend on what the link is about, the whole collection or one article.

'permissionTexts' completes the sentence “Whoever has the link can”, because a link works for everyone who has it.
Its texts say what surprises readers of other applications: a link to the collection also reaches the articles of the future, and the read state is the same for everyone.
The three permissions about links share one text, because the last two only reach links that the holder of the link creates.
AddArticles has no text for one article, because it has no effect there.
-}
module Eselsohr.Web.Wording
    ( Subject (..)
    , permissionTexts
    , withoutReading
    ) where

import Data.Set qualified as Set
import Data.Text (Text)
import Eselsohr.Capability (Permission (..), Permissions)

-- | What a link is about.
data Subject = TheCollection | TheArticle
    deriving stock (Eq, Show)

-- | The texts for these permissions, each with those that it stands for.
permissionTexts :: Subject -> Permissions -> [(Permissions, Text)]
permissionTexts subject permissions = [(named, text) | (group, text) <- texts, let named = Set.intersection (Set.fromList group) permissions, not (Set.null named)]
  where
    aboutLinks = [Delegate, InspectLinks, RevokeLinks]
    texts = case subject of
        TheCollection ->
            [ ([ReadArticles], "read all articles, also those added later")
            , ([AddArticles], "add articles")
            , ([ChangeReadState], "mark articles as read or unread, for everyone")
            , ([ChangeTitles], "change titles")
            , ([DeleteArticles], "delete articles permanently")
            , (aboutLinks, "create further links, which can’t do more than this one")
            ]
        TheArticle ->
            [ ([ReadArticles], "read the article")
            , ([ChangeReadState], "mark it as read or unread, for everyone")
            , ([ChangeTitles], "change its title")
            , ([DeleteArticles], "delete it permanently")
            , (aboutLinks, "create further links to it, which can’t do more than this one")
            ]

-- | What the other permissions among these allow without ReadArticles, one sentence for each limit.
withoutReading :: Subject -> Permissions -> [Text]
withoutReading subject permissions = case subject of
    TheCollection ->
        ["Marking articles as read and changing titles only works for someone who can read them." | changes]
            <> ["Deleting also works without reading, for articles known from another link." | DeleteArticles `Set.member` permissions]
    TheArticle -> ["Marking it as read and changing its title only works for someone who can read it." | changes]
  where
    changes = any (`Set.member` permissions) [ChangeTitles, ChangeReadState]
