## MODIFIED Requirements

### Requirement: Commands beside the running application
Backups and root resets SHALL work while the application runs, and leave it and its other collections usable.
A backup MUST hold a lock of the stored collection only while it copies it, and never while it checks the copy or waits for its output.
If the application blocks the collection, either of these commands waits for a limited time and then fails without output or changes.

#### Scenario: Slow destination
- **WHEN** a backup waits because nobody reads its output
- **THEN** the application still shows, adds, and deletes articles of this collection

#### Scenario: Blocked collection
- **WHEN** another connection keeps the collection locked for the whole waiting time
- **THEN** the command fails with a message that the collection is in use

### Requirement: Collection after a backup
A backup MUST NOT change the articles and grants of the stored collection.
`backup` only changes its file where SQLite does this for every program that opens it: it undoes an interrupted transaction, and moves a write-ahead log, which Eselsohr doesn’t create, into the file.
Operator guidance MUST NOT offer copying the file of a collection in use as a backup.

#### Scenario: Backup after an interrupted write
- **WHEN** `backup` copies a collection whose last write was interrupted and left a journal
- **THEN** the backup and the stored collection have the contents from before this write

## ADDED Requirements

### Requirement: Commands of an installation
The NixOS module SHALL install commands that back up and restore a collection, reset its owner, and clean up, which only root can run, with the user, the configuration, and the restrictions of the service.
The container image SHALL allow the same in the running container, or in a second one with its volume if a command needs the lock alone.
Input and output MUST NOT appear in the journal or a container’s log, and a failure MUST reach the operator with its message and a failing status.

#### Scenario: Backup
- **WHEN** the operator backs up a collection while the service or the container runs
- **THEN** the output contains its articles, and the journal or the log of the container contains none of them

#### Scenario: Reset
- **WHEN** the operator resets the owner of a collection while the service or the container runs
- **THEN** the application denies the previous owner URL, and the journal or the log doesn’t contain the new one

#### Scenario: Restore
- **WHEN** the operator stops the service or the container, restores a backup, and starts the application again
- **THEN** the owner URL shows the articles of the backup, and none that were added afterward

#### Scenario: Restore on a new server
- **WHEN** the operator restores a backup before the application has started there for the first time
- **THEN** the owner URL shows the articles of the backup after the start

#### Scenario: Unprivileged user
- **WHEN** another user of the server runs a command of the module
- **THEN** it fails without output, and every collection is unchanged

## REMOVED Requirements

### Requirement: Article-only export
**Reason**: The operator shouldn’t have to handle the bookmarks of others, and keeps backups for everything else.
**Migration**: Export the articles on the page of a link that can read the collection. “Export of all articles” in the new spec for bookmark files takes the place of this requirement.

### Requirement: Complete exports
**Reason**: There is no command for an export anymore.
**Migration**: “Complete exports” in the new spec for bookmark files.

### Requirement: Texts in an export
**Reason**: There is no command for an export anymore.
**Migration**: “Texts in an export” in the new spec for bookmark files.

### Requirement: Commands of a deployed application
**Reason**: The export is no longer one of them.
**Migration**: “Commands of an installation” says the same about the others.
