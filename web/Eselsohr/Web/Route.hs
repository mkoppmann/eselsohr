{- |
Module      : Eselsohr.Web.Route
Description : The route table of the web interface

'route' maps a method and the decoded path segments to a t'Route', or to 'Nothing' for every request outside of this table:

> GET  /b/<bearer>                    BearerPage
> GET  /b/<bearer>/<action>           BearerPage, except for the pages below
> GET  /b/<bearer>/link               SharePage
> GET  /b/<bearer>/links              LinksPage
> GET  /b/<bearer>/delete-collection  DeletionPage
> POST /b/<bearer>/add                BearerAction AddArticle
> POST /b/<bearer>/edit               BearerAction EditArticle
> POST /b/<bearer>/state              BearerAction ChangeReadState
> POST /b/<bearer>/delete             BearerAction DeleteArticle
> POST /b/<bearer>/link               BearerAction IssueLink
> POST /b/<bearer>/links              BearerAction RevokeLink
> POST /b/<bearer>/delete-collection  BearerAction DeleteCollection
> POST /b/<bearer>/open               BearerAction OpenLink
> GET  /deleted                       DeletionNotice
> GET  /deleted/collection            CollectionDeletionNotice

HEAD matches wherever GET does.
A browser keeps the target of a form as the address of a response that is no redirect, such as the one to a rejected submission, so a GET request for this address submits nothing and shows the page with the form, or the page of the bearer if the grant doesn’t permit it.
A trailing slash, which WAI decodes as a final empty segment, matches nothing.
The bearer stays raw text, which callers parse before they open a collection.
-}
module Eselsohr.Web.Route
    ( Route (..)
    , Action (..)
    , route
    ) where

import Data.Functor ((<&>))
import Data.Text (Text)
import Network.HTTP.Types (Method)

data Route
    = BearerPage Text
    | -- | The page with the forms for links.
      SharePage Text
    | -- | The page with the links below the presented one.
      LinksPage Text
    | -- | The page with the form that deletes the collection.
      DeletionPage Text
    | BearerAction Text Action
    | DeletionNotice
    | CollectionDeletionNotice
    deriving stock (Eq, Show)

data Action = AddArticle | EditArticle | ChangeReadState | DeleteArticle | IssueLink | RevokeLink | DeleteCollection | OpenLink
    deriving stock (Eq, Show)

route :: Method -> [Text] -> Maybe Route
route method segments = case segments of
    ["b", bearer] | readOnly -> Just (BearerPage bearer)
    ["b", bearer, verb]
        | method == "POST" -> BearerAction bearer <$> action verb
        | readOnly ->
            action verb <&> \case
                IssueLink -> SharePage bearer
                RevokeLink -> LinksPage bearer
                DeleteCollection -> DeletionPage bearer
                _ -> BearerPage bearer
    ["deleted"] | readOnly -> Just DeletionNotice
    ["deleted", "collection"] | readOnly -> Just CollectionDeletionNotice
    _ -> Nothing
  where
    readOnly = method == "GET" || method == "HEAD"

action :: Text -> Maybe Action
action = \case
    "add" -> Just AddArticle
    "edit" -> Just EditArticle
    "state" -> Just ChangeReadState
    "delete" -> Just DeleteArticle
    "link" -> Just IssueLink
    "links" -> Just RevokeLink
    "delete-collection" -> Just DeleteCollection
    "open" -> Just OpenLink
    _ -> Nothing
