{-# LANGUAGE MultilineStrings #-}

{- |
Module      : Eselsohr.Web.Style
Description : The stylesheet of the pages and its place in the content security policy

'stylesheet' is the whole design of the pages: one narrow column in the font of the system, with light or dark colors as the reader’s system asks for.
It is a constant that refers to no other resource and contains no data of a request or a collection.
Its colors are custom properties, declared once for each scheme, and the rules refer to them by name.

"Eselsohr.Web.Html" embeds it in every page, and 'styleSource' allows this text, and no other style, in the @style-src@ directive of the policy.
The digest doesn’t cover @style@ attributes, so browsers ignore them.
-}
module Eselsohr.Web.Style
    ( stylesheet
    , styleSource
    ) where

import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString (ByteString)
import Data.ByteString.Base64 qualified as Base64
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)

-- | The source expression that allows a @style@ element with exactly this stylesheet.
styleSource :: ByteString
styleSource = "'sha256-" <> Base64.encode (SHA256.hash (encodeUtf8 stylesheet)) <> "'"

-- Safari on a phone zooms in when a form field with a font below 16 pixels gets the focus, so fields inherit the font of the page.
stylesheet :: Text
stylesheet =
    """
    :root {
      color-scheme: light dark;
      --back: #fff; --text: #222; --quiet: #595959; --line: #767676; --link: #2458b3;
    }
    @media (prefers-color-scheme: dark) {
      :root { --back: #1a1a1a; --text: #e2e2e2; --quiet: #a8a8a8; --line: #858585; --link: #92b8f5; }
    }
    * { box-sizing: border-box; }
    body {
      margin: 0 auto; padding: 1rem; max-width: 42rem;
      background: var(--back); color: var(--text);
      font: 1rem/1.5 system-ui, sans-serif; overflow-wrap: anywhere;
    }
    h1 { margin: 0; font-size: 1.5rem; line-height: 1.25; }
    h2 { margin: 1.5rem 0 .5rem; font-size: 1.125rem; line-height: 1.375; }
    p { margin: .5rem 0; }
    a { color: var(--link); }
    :focus-visible { outline: 3px solid var(--link); outline-offset: 2px; }
    header { color: var(--quiet); font-size: .875rem; }
    ul { margin: 0; padding: 0; list-style: none; }
    li { margin-bottom: .75rem; padding: .5rem .75rem; border: 1px dotted var(--line); }
    label { display: block; margin-bottom: .5rem; }
    input {
      display: block; width: 100%; min-height: 2.75rem; padding: .5rem;
      border: 1px solid var(--line); background: var(--back); color: inherit; font: inherit;
    }
    button {
      min-height: 2.75rem; padding: .5rem .75rem;
      border: 1px solid; background: var(--back); color: var(--link); font: inherit; cursor: pointer;
    }
    """
