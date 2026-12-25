## Purpose

Defines how an operator maintains collection files offline through the CLI: schema migrations, backups and restores, article-only exports, root reset, and cleanup of deleted collection files.

## ADDED Requirements

### Requirement: Migrations are explicit CLI operations
Schema migrations SHALL run only as explicit offline CLI operations.
Opening a collection during a request MUST NOT migrate it, and web application code MUST have no operation that starts a migration.
A migration is never inferred from an exception during a request.

#### Scenario: Request opens an older schema
- **WHEN** a request opens a collection file with an older supported schema version
- **THEN** opening fails without changing the file

#### Scenario: Operator migrates a collection
- **WHEN** the operator runs the migration command for that collection
- **THEN** the file is migrated to the current schema version

### Requirement: Maintenance exclusion
Maintenance commands that change a collection file SHALL take an exclusion that works across processes and MUST refuse to run while the application has access to the data directory.
An in-process mutex does not satisfy this requirement.

#### Scenario: Application is running
- **WHEN** the operator starts a migration while the application process is running on the same data directory
- **THEN** the command refuses and leaves the file unchanged

#### Scenario: Application starts during maintenance
- **WHEN** the application starts while a maintenance command holds the exclusion
- **THEN** the application does not open collection files while the exclusion is held

### Requirement: Exact migration target
A migration SHALL identify the exact collection file and its current schema version before changing anything.
It MUST act only on the explicitly requested collection.

#### Scenario: Migrate one requested collection
- **WHEN** the operator migrates one collection in a data directory containing several
- **THEN** the command reports that file and its schema version and changes no other file

### Requirement: Backup before risky changes
A migration SHALL take a consistent backup of the collection before applying a risky step.

#### Scenario: Risky step follows a backup
- **WHEN** a migration includes a risky step
- **THEN** a consistent backup of the collection exists before that step runs

### Requirement: Transactional migration steps
A migration SHALL apply its steps in order and advance the schema version in one transaction, which commits only after every step and check succeeds.
It MUST keep every article, grant, and permission, and the migrated collection SHALL have the same schema objects, with the same SQL, as a new one.
A failed or interrupted step leaves the collection at its previous version and contents.

#### Scenario: Interrupted step
- **WHEN** a migration step fails or is interrupted
- **THEN** the collection keeps its previous schema version and contents

#### Scenario: Successful migration
- **WHEN** every migration step succeeds
- **THEN** the schema version advances to the target version

#### Scenario: Rebuilt table
- **WHEN** a migration rebuilds the table of articles or grants, to which other rows refer
- **THEN** every grant and permission is still stored afterward

### Requirement: Integrity check before advancing
A migration SHALL check constraints and database integrity before advancing the schema version, and MUST NOT advance it when a check fails.

#### Scenario: Constraint violation after a step
- **WHEN** a migrated collection violates a constraint or fails the integrity check
- **THEN** the migration fails without advancing the schema version

### Requirement: Unknown schemas are refused
Maintenance commands SHALL refuse collection files with a newer or unknown schema version and MUST leave them unchanged.

#### Scenario: File from a newer version
- **WHEN** the operator runs a migration on a file whose schema version is newer than the application supports
- **THEN** the command refuses and leaves the file unchanged

### Requirement: Consistent backups
A backup SHALL be a consistent copy of one collection, taken through the database's online backup mechanism or from a stopped application with all handles closed.
Copying a live database file MUST NOT be offered as a backup method.

#### Scenario: Backup while articles change
- **WHEN** the operator backs up a collection that the application may be using
- **THEN** the backup uses the online backup mechanism and opens as a valid collection with its stored identity and schema version

### Requirement: Backup contents
A backup SHALL contain the complete collection, including grant hashes and grant metadata.
Backups and restores MUST NOT store recoverable bearer URLs.

#### Scenario: Restore a backup
- **WHEN** the operator restores a backup
- **THEN** the restored collection contains the articles, grant hashes, and grant metadata from the time of the backup

### Requirement: Restore without a leftover journal
A restore SHALL replace the collection file together with any leftover journal, because SQLite would apply this journal to the restored file, also if only the journal is left.
It MUST check the backup like a migrated collection before it changes anything, and a restore that fails or is interrupted SHALL leave the collection as it was before, or no file if there was none.

#### Scenario: Restore after an interrupted write
- **WHEN** the operator restores a backup over a file whose last write was interrupted and left a journal
- **THEN** the restored collection has the contents of the backup

#### Scenario: Damaged backup
- **WHEN** the operator restores a backup that fails the integrity check
- **THEN** the command fails, and the stored collection is unchanged

### Requirement: Restore only the known schema
A restore SHALL compare the schema objects of the backup, with their SQL, with those of a new collection of the same schema version, before it reads a table or checks the integrity.
It MUST refuse a backup whose objects differ, since SQLite would run a foreign view, trigger, or virtual table with the queries of the application.

#### Scenario: A view in place of a table
- **WHEN** the operator restores a file in which `article` is a view
- **THEN** the command refuses it and leaves the stored collections unchanged

### Requirement: Move to another server
A restore SHALL also accept a data directory without a file for the collection of the backup, and create this file, readable and writable by its owner alone.
The identity in the backup determines the collection, whatever the name of the backup file is.
If this collection already has a file, the restore MUST refuse and name the collection, unless the operator explicitly asks to replace it.
The restored links keep their secrets, permissions, and deadlines, and work with the public origin of the new server.
Operator guidance SHALL state that the old copy keeps accepting these links until the operator deletes it, also after they are revoked on the new server.

#### Scenario: Restore on another server
- **WHEN** the operator restores a backup of the current schema version in the data directory of another server and opens the owner URL with the public origin of this server
- **THEN** the page shows the articles of the backup

#### Scenario: Renamed backup file
- **WHEN** the operator restores a backup whose file was renamed
- **THEN** the collection is stored under its own identity

#### Scenario: Backup of a stored collection
- **WHEN** the operator restores a backup without asking for a replacement, and the data directory contains a collection with the identity in the backup
- **THEN** the command names this collection and leaves it unchanged

#### Scenario: Revocation after a move
- **WHEN** a link is revoked on the new server while the old server still has its copy
- **THEN** the old server still accepts the link, as the operator guidance states

### Requirement: Article-only export
An article-only export SHALL contain the collection's articles and MUST exclude grant hashes and grant metadata.

#### Scenario: Export a collection
- **WHEN** the operator exports a collection's articles
- **THEN** the export contains the articles and no grant hash or grant metadata

### Requirement: Root reset
A CLI root reset SHALL revoke the collection's existing grant tree and issue a new root grant whose owner URL is shown once.
The previous owner URL and all its descendants MUST stop authorizing access.
The revocation and the new root commit together, with the write settings of protected operations, and a reset MUST refuse a collection without exactly one root grant, because it was deleted or damaged.

#### Scenario: Reset a lost owner link
- **WHEN** the operator resets the root of a collection
- **THEN** the command prints a new owner URL once, and the old owner URL and its descendants are denied

#### Scenario: Reset a deleted collection
- **WHEN** the operator resets the root of a collection that its owner deleted
- **THEN** the command fails, prints no URL, and leaves the file unchanged

#### Scenario: Interrupted reset
- **WHEN** a reset fails or is interrupted before it commits
- **THEN** the old owner URL still works

### Requirement: Deleted-file cleanup
Cleanup of deleted collection files SHALL run only when it can establish that no request holds the database.
It MUST NOT unlink a live database.
It SHALL first let SQLite recover an interrupted transaction, and remove a file only if its identity then matches its name, its schema version is supported, the integrity and foreign-key checks pass, and it stores no article, grant, or permission.
Every other file keeps its recovered contents, and those that can’t be recovered, fail a check, or have no root grant are reported.

#### Scenario: Cleanup with possible active handles
- **WHEN** cleanup cannot establish that no request holds a deleted collection's file
- **THEN** the file is not removed

#### Scenario: Collection deleted by its owner
- **WHEN** cleanup finds the file of a collection that its owner deleted
- **THEN** it removes the file

#### Scenario: Interrupted deletion
- **WHEN** cleanup finds a file whose deletion was interrupted before it committed and left a journal
- **THEN** the collection has its articles and grants again, and its file stays

#### Scenario: Damaged collection
- **WHEN** cleanup finds a file that is empty, fails the integrity check, or stores articles but no grant
- **THEN** it reports the file and leaves it unchanged

### Requirement: Other collections remain unchanged
Maintenance of one collection SHALL leave every other collection file unchanged, including collections that reuse the same article or grant IDs.

#### Scenario: Neighbor of a migrated collection
- **WHEN** the operator migrates, restores, resets, or cleans up one collection
- **THEN** the bytes of every other collection file are unchanged

### Requirement: Restored backups can restore revoked authority
Operator guidance SHALL state that restoring an old backup can restore formerly revoked grants, and that deleting a collection does not erase its backups.
Preventing this rollback needs external trusted state that the design does not supply.

#### Scenario: Restore after revocation
- **WHEN** a backup taken before a revocation is restored
- **THEN** the revoked grant authorizes access again, as the operator guidance states
