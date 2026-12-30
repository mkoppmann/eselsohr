{-# LANGUAGE MultilineStrings #-}

{- |
Module      : Eselsohr.Web.Style
Description : The stylesheet of the pages and its place in the content security policy

"Eselsohr.Web.Html" embeds the stylesheet in every page.
It is a constant without data of a request or a collection, and it refers to no other resource.
'styleSource' allows this text and no other style in the content security policy, so browsers ignore @style@ attributes.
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

-- | The source expression for @style-src@.
styleSource :: ByteString
styleSource = "'sha256-" <> Base64.encode (SHA256.hash (encodeUtf8 stylesheet)) <> "'"

-- Safari on a phone zooms in when a field with a font below 16 pixels gets the focus, so fields inherit the font of the page.
-- A font can draw a title, a tag, or the name of a link far outside its lines, for example one with many accents on a letter, and a browser can’t break one that counts as a single character, so the block around each cuts off what leaves it.
-- The lines of a heading are too low for the accents of some languages, such as Vietnamese, so its block has room for them.
-- A line can break on either side of such a block, also between a tag and its comma, unless the element around both forbids it.
-- WebKit places the bottom of such a block, and not its text, on the baseline, so the block aligns with the bottom of its line, where the comma behind a tag of several lines belongs too.
-- WebKit adds the text that a select cuts off to the width of the page, unless the select contains what it paints.
-- A browser refuses to submit a form with an invalid field that it doesn’t show, so the limit of additions stays visible while it is one.
-- WebKit lets the Tab key stop at a hidden field that has a box, so the rule for fields only covers those in a label.
stylesheet :: Text
stylesheet =
    """
    :root {
      color-scheme: light dark;
      --back: #fff; --text: #222; --quiet: #595959; --line: #767676;
      --link: #2458b3; --error: #a8201a; --fold: #c9d8f2;
    }
    @media (prefers-color-scheme: dark) {
      :root {
        --back: #1a1a1a; --text: #e2e2e2; --quiet: #a8a8a8; --line: #858585;
        --link: #92b8f5; --error: #ff9d94; --fold: #3c5580;
      }
    }
    * { box-sizing: border-box; }
    body {
      margin: 0 auto; padding: 1rem; max-width: 42rem;
      background: var(--back); color: var(--text);
      font: 1rem/1.5 system-ui, sans-serif; overflow-wrap: anywhere;
    }
    h1 { margin: 0; font-size: 1.5rem; line-height: 1.25; }
    h2 { margin: 1.5rem 0 .5rem; font-size: 1.125rem; line-height: 1.375; }
    p, .error, .notice { margin: .5rem 0; }
    a { color: var(--link); }
    :focus-visible { outline: 3px solid var(--link); outline-offset: 2px; }
    header, .quiet { color: var(--quiet); font-size: .875rem; }
    .notice, .error { padding: .5rem .75rem; border: 1px solid; border-left-width: .375rem; }
    .error { color: var(--error); }

    nav, .actions { display: flex; flex-wrap: wrap; gap: 0 1.5rem; margin-bottom: .75rem; }
    nav a, .actions a { min-width: 2.75rem; padding: .625rem 0; }
    [aria-current] { padding-bottom: .4375rem; border-bottom: .1875rem solid; color: inherit; font-weight: bold; text-decoration: none; }
    .pages span { margin: 0 auto; padding: .625rem 0; }

    ul { margin: 0; padding: 0; list-style: none; }
    li { margin-bottom: .75rem; padding: .5rem .75rem .375rem; border: 1px dotted var(--line); scroll-margin-top: 1rem; }
    li, li a, .error a, h2[dir], p[dir], bdi { overflow: clip; }
    .plain { margin: .5rem 0 .5rem 1.25rem; list-style: disc; }
    .plain li { margin: 0 0 .25rem; padding: 0; border: 0; overflow: visible; }
    li:target { border-style: solid; border-color: var(--link); }
    li h2, li .quiet { margin: 0; }
    li a, .error a, .notice a, h2[dir] { display: block; padding: .1875rem 0; }
    li a { font-weight: normal; text-decoration: none; }
    li a:hover { text-decoration: underline; }
    .unread {
      background: linear-gradient(to bottom left, transparent 50%, var(--fold) 50%) top right / 1.5rem 1.5rem no-repeat;
      clip-path: polygon(0 0, calc(100% - 1.5rem) 0, 100% 1.5rem, 100% 100%, 0 100%);
    }
    @media (forced-colors: active) {
      .unread { clip-path: none; }
    }
    .unread h2 { padding-right: 1.25rem; }
    .unread a { font-weight: bold; }

    summary { width: fit-content; padding: .625rem .25rem .625rem 0; overflow: hidden; color: var(--link); cursor: pointer; }
    details form { clear: both; padding-bottom: .75rem; }
    label { display: block; margin-bottom: .5rem; }
    label input, select {
      display: block; width: 100%; min-height: 2.75rem; padding: .5rem;
      border: 1px solid var(--line); background: var(--back); color: inherit; font: inherit;
    }
    select { contain: paint; }
    .search { display: flex; flex-wrap: wrap; align-items: end; gap: .75rem; margin: .75rem 0; }
    .search label { flex: 1 1 16rem; min-width: 0; margin: 0; }
    .search label + label { flex-basis: 10rem; }
    .search button { flex: none; }
    fieldset { margin: 0 0 .75rem; padding: 0; border: 0; }
    legend { margin-bottom: .5rem; padding: 0; }
    .choice { display: flex; gap: .25rem; }
    .detail { margin: 0 0 .75rem 2rem; }
    .choice:not(:has(:checked)) + .detail:not(:has(:invalid)),
    fieldset:has([value=read]:checked) .without-reading,
    fieldset:not(:has([value=read]:checked)) .with-reading { display: none; }
    [aria-invalid] { border: 2px solid var(--error); }
    [type=checkbox] {
      display: inline-block; width: 1.5rem; height: 1.5rem; min-height: 0; margin: 0 .25rem 0 0;
      flex: none; vertical-align: middle; accent-color: var(--link);
    }
    button {
      min-height: 2.75rem; padding: .5rem .75rem;
      border: 1px solid; background: var(--back); color: var(--link); font: inherit; cursor: pointer;
    }
    .main { background: var(--link); color: var(--back); }
    .state, li > button { float: left; margin-right: 1.5rem; }
    .state:last-child, li > button:last-child { float: none; margin: 0; }
    .state button, .actions button, li > button { padding: .5rem 0; border: 0; text-align: inherit; text-decoration: underline; }
    .edit + .delete { padding-top: .75rem; border-top: 1px dotted var(--line); }
    .delete button { color: var(--error); }
    time { white-space: nowrap; }
    .tags span { white-space: nowrap; }
    bdi { display: inline-block; max-width: 100%; vertical-align: bottom; white-space: normal; }
    """
