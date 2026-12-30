# Proposal

## Why

Someone who shares a collection has to tell the others whenever it contains something new.
A feed reader could do this, but it stores the address that it requests, often on the server of somebody else.

## What Changes

- A link that only allows reading a whole collection also has an Atom feed of the newest articles, maybe limited to a tag, a searched text, or both.
- The page of such a link names its feed, so a feed reader also finds it from the address of this page.
- The feed says when its link expires, and announces this a week before.
- The address of the server without a path shows a start page, which feeds name as their website.
- Whoever can pass on reading the collection can create a link for a feed with a name and a lifetime, and gets the address of the feed to pass on.

## Capabilities

### New Capabilities

- `collection-feed`: which links have a feed, what it contains, how it ends, and how often feed readers can request it.

### Modified Capabilities

- `web-interface`: the start page, the links to the feed, the form that creates one, and which parameters limit it.
- `link-sharing`: the defaults of a link for a feed.

## Non-goals

- Other formats, such as RSS or JSON Feed, because feed readers support Atom.
- The text of the articles, which Eselsohr doesn’t store.
- Telling feed readers whether an article has been read, or learning it from them.
- Notifying feed readers, instead of waiting for their requests.

## Dependencies and approval gates

This change depends on no other one and needs no new dependency, permission, or stored state.

## Impact

- The routes and pages of the web interface, and a module that renders the feed.
- `docs/security-model.md`, `docs/architecture.md`, and the README.
