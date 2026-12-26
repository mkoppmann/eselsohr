{-# LANGUAGE DerivingVia #-}

{- |
Module      : Eselsohr.Fetch
Description : Capability to learn the titles of public websites

If there is no title, 'fetchTitle' doesn’t tell the reason, because a holder could otherwise ask which hosts exist in the network of the server.
The time that it takes can still depend on the reason.
A fetch can take some seconds, so it belongs in no transaction.
The title is as untrusted as one that a holder enters, because anyone can run the website.

"Eselsohr.Fetch.Http" of the private library makes the capability, with the checks of "Eselsohr.Fetch.Visit" and "Eselsohr.Fetch.Address".
Its type parameter is the scope of a computation, as in "Eselsohr.Store".

> titleOr :: (e <: es) => PublicWeb e -> Title -> WebUrl -> Eff es Title
> titleOr web fallback url = fromMaybe fallback <$> fetchTitle web url
-}
module Eselsohr.Fetch
    ( PublicWeb (..)
    , fetchTitle
    ) where

import Bluefin.Compound (Generic, Handle, OneWayCoercible (..), OneWayCoercibleHandle (..), gOneWayCoercible, mapHandle)
import Bluefin.Eff (Eff, type (<:))
import Eselsohr.Article (Title)
import Eselsohr.WebUrl (WebUrl)

-- | The authority to learn the titles of public websites.
newtype PublicWeb e = PublicWeb
    { fetchTitleImpl :: WebUrl -> Eff e (Maybe Title)
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle PublicWeb

instance (e <: es) => OneWayCoercible (PublicWeb e) (PublicWeb es) where
    oneWayCoercibleImpl = gOneWayCoercible

fetchTitle :: (e <: es) => PublicWeb e -> WebUrl -> Eff es (Maybe Title)
fetchTitle = fetchTitleImpl . mapHandle
