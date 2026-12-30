{- |
Module      : Eselsohr.Web.FixedPage
Description : Pages without request data

No t'FixedPage' takes request data, so none can echo a bearer, a path, or submitted text.
'InvalidLinkPage' answers an unknown route, an unusable bearer, and a submission that the grant doesn’t permit, without saying which.
The two notices are for holders whose bearer ended with what they deleted.
'BusyTransferPage' answers imports and exports, for which only a few can run at the same time, and 'FileNotReceivedPage' an import whose file took too long to arrive.
'BusyOpeningPage' and 'FailedOpeningPage' answer the submission that opens a one-time link, because the link may be open already, and then only the same form leads to its new address.
-}
module Eselsohr.Web.FixedPage
    ( FixedPage (..)
    , renderFixedPage
    ) where

import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Eselsohr.Web.Html (document)
import Lucid

data FixedPage
    = StartPage
    | InvalidLinkPage
    | DeletionNoticePage
    | CollectionDeletionNoticePage
    | BadRequestPage
    | BodyTooLargePage
    | BusyPage
    | ServerErrorPage
    | BusyOpeningPage
    | FailedOpeningPage
    | BusyTransferPage
    | FileNotReceivedPage
    deriving stock (Eq, Show, Enum, Bounded)

renderFixedPage :: FixedPage -> LazyByteString
renderFixedPage =
    renderBS . \case
        StartPage ->
            layout "Collections of web articles" "Each collection on this server opens only with a link of its own."
        InvalidLinkPage ->
            document "Link not valid" "Link not valid" $ do
                p_ "This link doesn’t lead to a collection. It may be mistyped, expired, or revoked, or what it led to was deleted."
                p_ "A one-time link stops working once someone opens it and gets a new address. If you have that address, use it. If not, tell the person who sent you the link."
        DeletionNoticePage ->
            layout "Article deleted" "The article was deleted. The link you used was limited to this article and no longer works."
        CollectionDeletionNoticePage ->
            layout "Collection deleted" "The collection was deleted with all its articles, and its links no longer work. Backups of the server can still contain it."
        BadRequestPage ->
            layout "Bad request" "The server could not understand the request."
        BodyTooLargePage ->
            layout "Request too large" "The submitted form or file is larger than the server accepts, so nothing was changed. Go back in the browser to send less. A bookmark file can have at most 16 MB."
        BusyPage ->
            layout "Busy" "The collection is busy. Please try again in a moment."
        ServerErrorPage ->
            layout "Server error" "The request could not be completed. Please try again later."
        BusyOpeningPage ->
            layout "Busy" "The collection is busy. Reload this page in a moment and let the browser send the form again, because the link may be open already, and only this form leads to its new address."
        FailedOpeningPage ->
            layout "Server error" "The request could not be completed. Reload this page later and let the browser send the form again, because the link may be open already, and only this form leads to its new address."
        BusyTransferPage ->
            layout "Busy" "The collection is busy, or too many others are importing or exporting bookmarks. Nothing was changed. Please try again in a moment."
        FileNotReceivedPage ->
            layout "File not received" "The file did not arrive within a minute, so nothing was imported. Please try again with a smaller file or a faster connection."

layout :: Text -> Text -> Html ()
layout heading = document heading heading . p_ . toHtml
