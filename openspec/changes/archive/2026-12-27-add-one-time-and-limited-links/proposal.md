# Proposal

## Why

A link that someone sends stays in the history of a chat or a mailbox, where it works for everyone who finds it until it expires.
And someone who should contribute a single article gets a link that adds as many as the collection has room for.

## What Changes

- A holder can create a one-time link, whose page only has a button that opens it.
  Pressing it replaces the address, so the one that was sent stops working.
- Requests for the page change nothing, so the preview of a chat doesn’t use the link up.
- A holder can limit how many articles a link adds, for example to one.
- The list of created links shows whether a one-time link was opened, and how many additions are left.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `capability-grants`, `operation-policy`: unopened grants, and limited additions.
- `bearer-credentials`: how the secret of an opened link is derived.
- `link-sharing`: what one-time links and limited additions promise, and what they don’t.
- `application-store`, `protected-article-operations`: opening a link and counting additions, each in one transaction.
- `web-interface`, `article-management`, `public-web-fetch`: the page of an unopened link, and the pages and fetches of a link with limited additions.
- `collection-storage`, `collection-maintenance`, `security-boundaries`: the stored state, and what a restored backup undoes.

## Non-goals

- Counting how often a page is viewed, because a preview would count too.
- Limits for anything besides additions.
- Finding out who opened a link, or storing when.

## Dependencies and approval gates

This change depends on no other one, but changes the schema twice.
The decision [opened-lifetime](../../../decisions/opened-lifetime.md) is open.

## Impact

- The schema, so collections and backups from before have to be made again.
- The grants and the operation policy, the operations for links and additions, and the pages for both.
- `docs/security-model.md`, `OPERATING.md`, and the README.
