{- |
Module      : Eselsohr.Web.Route
Description : The route table of the web interface

'route' maps a method and the decoded path segments to a t'Route', or to 'Nothing' for every request outside of this table:

> GET  /b/<bearer>                    BearerPage
> GET  /b/<bearer>/<action>           BearerPage, except for the pages below
> GET  /b/<bearer>/link               SharePage
> GET  /b/<bearer>/links              LinksPage
> GET  /b/<bearer>/delete-collection  DeletionPage
> GET  /b/<bearer>/feed               Feed
> GET  /b/<bearer>/import             ImportPage
> GET  /b/<bearer>/export             Export
> POST /b/<bearer>/add                BearerAction AddArticle
> POST /b/<bearer>/edit               BearerAction EditArticle
> POST /b/<bearer>/state              BearerAction ChangeReadState
> POST /b/<bearer>/delete             BearerAction DeleteArticle
> POST /b/<bearer>/link               BearerAction IssueLink
> POST /b/<bearer>/links              BearerAction RevokeLink
> POST /b/<bearer>/delete-collection  BearerAction DeleteCollection
> POST /b/<bearer>/open               BearerAction OpenLink
> POST /b/<bearer>/import             BearerAction ImportBookmarks
> GET  /                              Start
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
    , bearerPath
    , feedAt
    , actionPath
    , exportPath
    ) where

import Data.Functor ((<&>))
import Data.List (find)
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
    | -- | The newest articles for feed readers.
      Feed Text
    | -- | The page with the form for an import.
      ImportPage Text
    | -- | The file with all articles.
      Export Text
    | BearerAction Text Action
    | -- | The page for those who open the address of the server without a link.
      Start
    | DeletionNotice
    | CollectionDeletionNotice
    deriving stock (Eq, Show)

data Action = AddArticle | EditArticle | ChangeReadState | DeleteArticle | IssueLink | RevokeLink | DeleteCollection | OpenLink | ImportBookmarks
    deriving stock (Eq, Show, Enum, Bounded)

route :: Method -> [Text] -> Maybe Route
route method segments = case segments of
    ["b", bearer] | readOnly -> Just (BearerPage bearer)
    ["b", bearer, "feed"] | readOnly -> Just (Feed bearer)
    ["b", bearer, "export"] | readOnly -> Just (Export bearer)
    ["b", bearer, name]
        | method == "POST" -> BearerAction bearer <$> actionNamed name
        | readOnly ->
            actionNamed name <&> \case
                IssueLink -> SharePage bearer
                RevokeLink -> LinksPage bearer
                DeleteCollection -> DeletionPage bearer
                ImportBookmarks -> ImportPage bearer
                _ -> BearerPage bearer
    [] | readOnly -> Just Start
    ["deleted"] | readOnly -> Just DeletionNotice
    ["deleted", "collection"] | readOnly -> Just CollectionDeletionNotice
    _ -> Nothing
  where
    readOnly = method == "GET" || method == "HEAD"

-- | The path of the page of a bearer.
bearerPath :: Text -> Text
bearerPath bearer = "/b/" <> bearer

-- | The address of the feed for the address of the bearer’s page.
feedAt :: Text -> Text
feedAt = (<> "/feed")

-- | The path of the file with all articles.
exportPath :: Text -> Text
exportPath bearer = bearerPath bearer <> "/export"

-- | The path to which a form of this action posts.
actionPath :: Text -> Action -> Text
actionPath bearer action = bearerPath bearer <> "/" <> actionName action

actionName :: Action -> Text
actionName = \case
    AddArticle -> "add"
    EditArticle -> "edit"
    ChangeReadState -> "state"
    DeleteArticle -> "delete"
    IssueLink -> "link"
    RevokeLink -> "links"
    DeleteCollection -> "delete-collection"
    OpenLink -> "open"
    ImportBookmarks -> "import"

actionNamed :: Text -> Maybe Action
actionNamed name = find ((== name) . actionName) [minBound .. maxBound]
