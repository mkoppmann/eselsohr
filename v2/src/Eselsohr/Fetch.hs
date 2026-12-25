{-# LANGUAGE DerivingVia #-}

{- |
Module      : Eselsohr.Fetch
Description : Capability to learn the titles of public websites

With a t'PublicWeb' application code learns the title of the page behind a URL, and nothing else about it.
'fetchTitle' returns 'Nothing' if there is no title, without the reason, because a holder could otherwise ask which hosts exist in the network of the server.
The time that it takes can still depend on the reason.
It never fails in another way, but it can take some seconds, so it belongs in no transaction.

The title comes from a website that anyone can run, so it is as untrusted as one that a holder enters, and follows the same rules.

The capability contains no connection, and this module provides no way to open one; "Eselsohr.Fetch.Http" of the private library does, with the checks of "Eselsohr.Fetch.Visit" and "Eselsohr.Fetch.Address".
The type parameter is the scope of the computation that it was made for, as in "Eselsohr.Store".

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

-- | The title of the page behind a URL, if there is one that an article can have.
fetchTitle :: (e <: es) => PublicWeb e -> WebUrl -> Eff es (Maybe Title)
fetchTitle = fetchTitleImpl . mapHandle
