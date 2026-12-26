# Proposal

## Why

Operators need backups, exports, and a way to recover lost owner access, and nothing removes the files of deleted collections yet.
Some of this replaces or removes files that a running application may have open, which damages collections unless both exclude each other.
This change covers milestone M9: make persisted data maintainable without undermining collection boundaries.

## What Changes

- Add a lock of the collections directory, which the application and all commands share, and which a command that replaces or removes files holds alone.
- Add backups of one collection while the application runs, and a restore, which also moves a collection to another server; backups include grant hashes and metadata.
- Add a command that stores backups of all collections in a directory and deletes them after 30 days, and run it daily on NixOS if the operator wants this.
- Refuse collections and backups with another schema version, and backups that define anything other than a new collection.
- Add an article-only export for browsers and bookmark managers, which excludes grant hashes and metadata.
- Add a command that revokes every link to a collection and issues a new one-time owner URL.
- Add cleanup of deleted collection files.
- State in operator guidance that restoring an old backup can restore revoked authority.

## Capabilities

### New Capabilities

- `collection-maintenance`: operator maintenance of collection files, covering the lock, backups, restores, exports, root reset, and deleted-file cleanup.

### Modified Capabilities

- `collection-administration`: the creation also prints the identifier of the collection.
- `collection-deletion`: the guidance names the cleanup, until which the file stays.
- `collection-storage`: SQLite may also move a write-ahead log into the file.
- `runtime-configuration`: commands read paths as UTF-8 in every locale.

## Non-goals

- A central admin database, backup fleet, or admin UI.
- Migrations during requests, and a command for migrations before there is a second schema version.
- Copying backups to another machine, encrypting them, and running commands on a schedule outside NixOS.
- Preventing rollback through restored backups, which needs external trusted state.
- Claiming that deletion removes backups.
- An import of articles, whether from other services or from an article-only export.

## Dependencies and approval gates

Depends on the grant and deletion semantics of `add-link-sharing-and-owner-lifecycle` (M7).
This change keeps the agreed offline migrations possible and consumes the preferred per-collection SQLite files.
Root reset and deleted-file cleanup rely on D5, by which a collection without grants and articles is deleted; see the design of [add-link-sharing-and-owner-lifecycle](../archive/2026-12-25-add-link-sharing-and-owner-lifecycle/design.md).

## Impact

- New modules of the storage adapter and commands for backups, restore, export, root reset, and cleanup; web application code gains no maintenance operation.
- A file named `lock` in the collections directory, which the first command creates, and which the server and `create-collection` have to lock before they start.
- Commands of the NixOS module, and the container, whose image already runs every command.
- Operator documentation for backup, restore, and their security limits.
