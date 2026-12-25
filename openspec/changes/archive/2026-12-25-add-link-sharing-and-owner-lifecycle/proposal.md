# Proposal

## Why

The pure operation policy already decides issuance, inspection, revocation, and owner deletion, but no protected operation or page performs them.
Sharing is the reason Eselsohr uses capabilities, and its limits only become observable once real links are issued, inspected, revoked, and deleted with real transactions and HTTP boundaries.
The legacy sharing model lists links by category and reconstructs usable bearer URLs from stored tokens, which lets access to one grant discover others.
This change covers milestone M7: make delegated access and its limits observable in real software.

## What Changes

- Limit how many articles a collection holds, with a quota that the operator can change, before links let others add to it.
- Issue bounded child links in a write transaction, limit their number, and show each new URL once.
- Let the owner issue links for their own devices, which default to 90 days, and links to share, which default to seven, each with an optional name.
- Issue add-only links for contributors, who submit articles through the add-only receipt from `add-manual-bookmark-web`.
- Show the permissions, scope, and deadline of descendant links, and revoke selected subtrees.
- Show the time left beside each deadline.
- Let the owner delete the whole collection through the web interface.

## Capabilities

### New Capabilities

- `link-sharing`: issuing child links, their lifetimes, inspecting descendant metadata, and revoking subtrees.
- `collection-deletion`: owner-only deletion of a whole collection and its limits.

### Modified Capabilities

- `article-management`: a quota of articles per collection.
- `runtime-configuration`: a variable for this quota.
- `application-store` and `protected-article-operations`: an addition reports a full collection, and an operation that returns a deadline also returns the time of its transaction. The delta for this time follows with its task.
- `application-store` and `protected-article-operations`: issuing a link, listing links, revoking one, and deleting the collection are protected operations with capabilities of their own, and the description of a grant names what a link below it can permit.
- `operation-policy`: whether a grant can inspect links at all, and whether it can revoke them, are decisions of their own.
- `web-interface`: a request that issues a link is answered with the new link instead of a redirect, and the forms for links, the list of issued links, and the form that deletes the collection have pages of their own.
- `page-design`: a title that another person chose can’t cover other entries of a list, and the title of a page after a rejected deletion of the collection says that nothing was deleted.
- `module-authority`: the executable chooses the quota like the rest of the host.

## Non-goals

- User accounts, reusable-token recovery, or any way to display an issued URL again.
- Root revocation or replacement, which belong to the CLI root reset in `add-offline-maintenance`.
- Deleted-file cleanup, backups, restore, and migrations, which belong to `add-offline-maintenance` (M9).
- Automatic metadata fetching or any dependency on `add-restricted-metadata-fetch`.
- Claims that deletion removes backups.

## Dependencies and approval gates

Depends on `add-scoped-store-effects` and `add-manual-bookmark-web` for the transaction and web foundations, on `add-page-design` for the structure and style of its forms, and on the approved pure policy in [operation-policy](../../../specs/operation-policy/spec.md) and [capability-grants](../../../specs/capability-grants/spec.md).
The author approved D5, the deletion lifecycle described in `design.md`.
The author also approved a collection quota of 5,000 articles by default, which the operator can change.
How many links a collection may have is the open decision [link-limit](../../../decisions/link-limit.md), with an assumption.
Owner-link recovery UX and backup retention expectations remain open human choices; see `design.md`.

## Impact

- New protected issuance, inspection, revocation, and collection deletion operations in the private adapter, exposed through Store capabilities.
- The quota check in the protected addition, with its result in the Store and its response, and the variable that sets the quota.
- New sharing and management pages and POST routes.
- SQLite race tests and HTTP tests for issuance, revocation, and deletion.
