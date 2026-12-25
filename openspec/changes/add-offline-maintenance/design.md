# Design

## Context

Each collection is one SQLite file, `data/collections/<collection-id>.sqlite`; see [collection storage](../../specs/collection-storage/spec.md).
Its schema version is stored in SQLite's `user_version`, and opening accepts only version 1, rejecting zero, negative, and newer versions without initializing or migrating the file.
Initialization installs the schema and identity atomically into an already-open empty database, without creating a file or root grant.
Writes require existing DELETE journaling, and the adapter never converts journal modes.
Initial deployment supports one application process per data directory.

No central index is needed for normal requests: the capability carries the public locator.
The operator CLI can enumerate files for explicitly requested maintenance.
This avoids an extra schema, central bearer store, and cross-file transaction protocol, but does not remove the runtime's authority over the data directory.

## Goals / Non-Goals

**Goals:**

- Maintenance that preserves collection boundaries and fails without partial changes.
- Honest operator guidance about what backups and restores can and cannot undo.

**Non-Goals:**

- Scanning every database during a request.
- Protection against restored backups, which would need external trusted state.

## Decisions

### Offline migrations with a small explicit version mechanism

Schema migrations are explicit offline CLI operations, and opening a collection during a request must not silently migrate it.
Use a small explicit version mechanism such as `user_version`; never infer a migration from an exception in a request.
`Store.Migrate` is CLI-only authority, not an operation available to web application code.

| Choice | Alternatives | Recommendation and cost |
| --- | --- | --- |
| Migrations | Explicit numbered SQL; migrant-sqlite-simple; automatic migration on request | Offline migration is agreed. Prefer small explicit steps in one transaction; evaluate [migrant-sqlite-simple](https://hackage.haskell.org/package/migrant-sqlite-simple) if it reduces bookkeeping without hiding failure semantics. |

The migration library's existence is not evidence that automatic request-time migrations are safe.

### Migration procedure

Offline migrations take maintenance exclusion, identify the exact file and schema version, back up before risky changes, apply the ordered steps in one transaction, check constraints and integrity, and advance the version only on success.
A transaction for each step was rejected, because a crash between two steps would leave contents that neither version describes.
Rebuilding a table while foreign keys are enabled deletes the rows that refer to it, and the integrity and foreign-key checks still pass.
The migration therefore disables them for the rebuild and compares the articles, grants, and permissions before it commits.
They refuse newer or unknown schemas and concurrent application access.

### Cross-process maintenance exclusion

Maintenance needs an explicit cross-process exclusion mechanism, not merely an in-process mutex, because the application and the CLI are separate processes.
The mechanism needs review before this change depends on it.

### Backups and exports

For backups, use the [SQLite backup API](https://www.sqlite.org/backup.html) or a stopped application with all handles closed, not an arbitrary live-file copy.
Backups include grant hashes and metadata; article-only exports deliberately exclude them.
A restore also removes a leftover journal, even if the collection file is missing, since SQLite would apply it to the restored one.
It checks a temporary copy of the backup, lets SQLite recover the stored collection, so that no journal is left, and then renames the copy.
Removing the journal of an intact collection instead would damage it if the restore stopped before the rename.

A backup also moves a collection to another server, where the restore creates the file.
Its bearers stay valid there, because their digests depend on the collection and the secret and not on the public origin, so holders only replace the origin in their links.
The restore takes the identity from the backup and not from the name of its file, since an operator may have renamed it.
Everyone with a link to a collection knows its identity, so a forged backup could name the collection of someone else on the same server.
The restore therefore replaces a stored collection only if the operator asks for it.

SQLite runs the views, triggers, and virtual tables of a file with the queries of the application, and the integrity check calls the code of virtual tables.
A forged backup could use this to reach a defect of SQLite, or to show and change other data than the queries say.
The restore therefore first compares the schema objects of the copy, with their SQL, with those of a new collection of the same schema version.
A migrated collection therefore needs exactly the schema of a new one, and the executable keeps the schema of each version whose backups it accepts.
A migration that rebuilds a table creates it under its final name, because SQLite changes the stored SQL when a table is renamed.
Checking only the identity and the version was rejected, because a file in which `article` is a view passes both.

An import of articles was rejected.
Moving a collection doesn’t need one, and each format would bring a parser for untrusted files and rules for invalid and duplicate URLs.

Use WAL or a connection pool only after measuring a need and reviewing their backup, cleanup, and lifetime costs.

### Root reset

The owner may inspect its own root metadata and manage all proper descendants, but root revocation and replacement belong to the CLI reset.
CLI root reset revokes the old tree and issues a new one-time owner URL.
As with any issuance, the new URL is shown once and only its hash is stored.

The revocation and the new root are committed in one transaction, because a collection that was left without a grant in between would look deleted.
This transaction requires exactly one stored root, so a reset can’t give a new owner to a collection that was deleted or damaged.
An operator who wants such a collection back restores a backup.
Like a protected write, the reset needs synchronized journals, since a power loss could otherwise bring a stolen owner link back.

### Deleted-file cleanup

Owner deletion removes articles and grants in one transaction and keeps the file, as D5 in the design of [add-link-sharing-and-owner-lifecycle](../add-link-sharing-and-owner-lifecycle/design.md) describes.
Cleanup takes the maintenance exclusion, so no request holds the file, and opens it like the application does, which recovers an interrupted transaction.
A read that ignores the journal could take a collection for deleted although its deletion never committed.
The cleanup then removes the file only if all of these hold:

- the stored identity matches the file name, and the schema version is supported,
- the integrity and foreign-key checks pass, and
- no article, grant, or permission is stored.

The command leaves every other file alone, and reports those that can’t be recovered, fail a check, or have no root.
File removal and backup retention must be explained separately from logical deletion.

### No central index

| Choice | Alternatives | Recommendation and cost |
| --- | --- | --- |
| Central index | No index; non-secret catalogue; global grant/secret store | No index now. Operator enumeration suffices; no cross-collection product query earns a central authority. |

A central database becomes reasonable if global search, a quota across collections, accounts, or fleet-wide atomic administration become real requirements; none are currently in scope.

### Tests

Migration tests cover old supported schemas, interrupted steps, future-version refusal, and unchanged neighboring collections.
Maintenance tests also cover failure recovery and restored revocation semantics, using real temporary databases.

## Risks / Trade-offs

- [An old backup restored brings back formerly revoked grants] → Operator guidance states it; preventing rollback needs external trusted state that this small design does not supply.
- [After a move, the collection on the old server still accepts every link, also one that is revoked on the new server] → Operator guidance asks the operator to stop the old application before the backup and to delete the old copy before starting it again.
- [A forged backup reaches a defect of SQLite before or despite the comparison of its schema] → SQLite still has to parse this schema and the file format. The command runs offline on a copy, so a crash leaves the stored collections unchanged, but a worse defect could act with the rights of the operator. Accepted, since only the operator chooses the file.
- [Deleting a collection does not erase backups] → Explain file removal and backup retention separately from logical deletion.
- [Backups contain article URLs and text that may themselves be sensitive] → Hash-only grant records do not disclose reusable bearer secrets, but backups still need the same protection as the data directory.
- [Per-collection files need extra open, migration, and backup coordination] → Accepted for limiting each connection to one collection and allowing independent export; it is not operating-system isolation.
- [A shared process and disk remain a cross-collection availability dependency] → Maintenance touches only the requested collection and leaves the others unchanged.

## Open Questions

- The cross-process exclusion mechanism and its review.
- Whether `migrant-sqlite-simple` reduces bookkeeping without hiding failure semantics.
- The restore procedure and how it interacts with the exclusion.
- Owner-link recovery UX around root reset.
- Backup retention expectations.
- The format of the article-only export, which Eselsohr doesn’t read back. The bookmark file that browsers exchange would suit other bookmark managers, but it has no field for the read state.
