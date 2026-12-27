# collection-maintenance Specification

## Purpose
How an operator backs up, restores, exports, and cleans up collections and replaces their owner links with commands of the executable, and how these commands and the running application stay out of each other’s way.

## Requirements

### Requirement: Lock of the collections directory
Every command that opens collection files, including the server, SHALL first lock the collections directory and hold this lock until its process ends, whatever the reason.
A command that replaces or removes stored collections MUST hold it alone, and all others share it.
A command that doesn’t get the lock MUST fail with a message, without waiting, listening, or changing a collection.
Other programs, other machines, and versions of Eselsohr without this lock don’t notice it.

#### Scenario: Restore while the application runs
- **WHEN** the operator starts a restore or a cleanup while the server runs on the same collections directory
- **THEN** the command fails with a message that Eselsohr has to be stopped, and every collection file is unchanged

#### Scenario: Application starts during a restore
- **WHEN** the server starts while a restore holds the lock
- **THEN** it ends with a failing status before it listens or opens a collection

#### Scenario: Two data directories with the same collections
- **WHEN** the `collections` directories of two data directories are links to the same directory
- **THEN** a command for one of them excludes those for the other

### Requirement: User of a command
Every command that opens collection files MUST refuse to run if its user doesn’t own the collections directory, because the service couldn’t open the files that it creates.
Only this user can read the collections, backups, and copies that a command creates, also temporary ones.

#### Scenario: Command of another user
- **WHEN** root runs a command on a collections directory that belongs to the user of the service
- **THEN** the command fails and creates no file

### Requirement: Advice that keeps the articles
A message or the guidance for operators MUST NOT recommend deleting a file or a backup that may contain the only copy of articles that somebody still needs.
If it names a deletion as a way out, it SHALL say when this is right, such as after a removal on purpose, and recommend a restore for the other cases.
The guidance SHALL show how to keep a file that `backup` refuses before a restore replaces it, because it may contain articles that the backup lacks.

#### Scenario: Empty file
- **WHEN** a command finds an empty file of a collection
- **THEN** its message recommends restoring a backup, and deleting the file only if there is none

### Requirement: Commands beside the running application
Backups, exports, and root resets SHALL work while the application runs, and leave it and its other collections usable.
Backups and exports MUST hold a lock of the stored collection only while they copy it, and never while they check the copy or wait for their output.
If the application blocks the collection, each of these commands waits for a limited time and then fails without output or changes.

#### Scenario: Slow destination
- **WHEN** a backup waits because nobody reads its output
- **THEN** the application still shows, adds, and deletes articles of this collection

#### Scenario: Blocked collection
- **WHEN** another connection keeps the collection locked for the whole waiting time
- **THEN** the command fails with a message that the collection is in use

### Requirement: Collection of a command
A command for one collection SHALL take its identifier as an argument, in the form that names its file, except for a restore, which takes it from the backup.
It MUST refuse a file that stores another identity.

#### Scenario: Malformed identifier
- **WHEN** the operator passes something that is not a collection identifier, such as a path
- **THEN** the command fails without opening a file

### Requirement: Other collections remain unchanged
Maintenance of one collection SHALL leave every other collection file unchanged, including collections that reuse the same article or grant IDs.

#### Scenario: Neighbor of a maintained collection
- **WHEN** the operator backs up, restores, or resets one collection
- **THEN** the bytes of every other collection file are unchanged

### Requirement: Other schema versions are refused
Maintenance commands SHALL refuse collection files and backups with another schema version than the current one and MUST leave the stored files unchanged.
Only a restore that the operator asks to replace a collection also replaces a stored file with another version, because this is the way back to an earlier version of Eselsohr.
No command migrates a file.

#### Scenario: File from a newer version
- **WHEN** the operator runs a command other than a restore on a file with a newer schema version
- **THEN** the command refuses and leaves the file unchanged

#### Scenario: Return to an earlier version
- **WHEN** the operator asks to replace a stored collection of a newer schema version with a backup of the supported one
- **THEN** the collection is the backup

### Requirement: Consistent backups
A backup SHALL be a complete copy of one collection, with the hashes and metadata of its grants, in the state between two transactions.
It MUST NOT contain a bearer, or anything of articles and grants that were deleted before.
The command SHALL check the copy like a restore does, and fail without output if the check fails, so that every complete backup can be restored.
This check doesn’t decode articles and grants, so it accepts malformed ones that the schema allows.

#### Scenario: Backup while articles change
- **WHEN** the operator backs up a collection to which the application adds articles at the same time
- **THEN** the backup can be restored and contains every article that was stored before the command started

#### Scenario: Backup after a deletion
- **WHEN** the operator backs up a collection from which an article was deleted
- **THEN** the title, the URL, and the tags of this article are nowhere in the backup

#### Scenario: Damaged collection
- **WHEN** the operator backs up a collection that fails the integrity check, whose file is shorter or longer than its header says, or whose owner deleted it
- **THEN** the command fails and writes nothing to standard output

### Requirement: Collection after a backup
Backups and exports MUST NOT change the articles and grants of the stored collection.
`backup` and `export` only change its file where SQLite does this for every program that opens it: it undoes an interrupted transaction, and moves a write-ahead log, which Eselsohr doesn’t create, into the file.
Operator guidance MUST NOT offer copying the file of a collection in use as a backup.

#### Scenario: Backup after an interrupted write
- **WHEN** `backup` copies a collection whose last write was interrupted and left a journal
- **THEN** the backup and the stored collection have the contents from before this write

### Requirement: Output of a backup
`backup` SHALL write to standard output, and MUST refuse a terminal.
If it is interrupted or its output fails, it SHALL end with a failing status if it still can, and a restore MUST refuse the incomplete output.
It leaves no contents of the collection in another file of the data directory.

#### Scenario: Full destination
- **WHEN** the output of a backup goes to a full disk
- **THEN** the command fails, and a restore refuses the incomplete file

#### Scenario: Killed backup
- **WHEN** a backup is killed while it writes its output
- **THEN** the collections directory contains no copy of the collection

### Requirement: Stored backups
The command `backup-all` SHALL store a backup of every collection in an existing directory that the operator names, in a new file.
The name of this file consists of the identifier of the collection and the time in UTC at which the backup began.
A file MUST NOT get this name before the backup is complete and synchronized, or replace another file.
The command MUST NOT change or delete a path that a file in the collections directory names.

#### Scenario: Backups of all collections
- **WHEN** the operator runs `backup-all` twice while the application is running
- **THEN** the directory contains two backups of each collection, which a restore accepts, and no other user can read them

#### Scenario: Interrupted run
- **WHEN** the command is killed or the disk is full while it stores a backup
- **THEN** no incomplete file has the name of a backup, and the next run succeeds

### Requirement: Collections without a new backup
A collection that `backup-all` can’t back up MUST NOT prevent the backups of the others.
The command MUST name every collection without a new backup and end with a failing status, also if a collection has backups in the directory but no file.
Only a collection that its owner deleted needs no new backup.
It counts as deleted if its copy passes every other check and contains neither articles nor grants.

#### Scenario: Damaged collection among others
- **WHEN** one of the collections is damaged
- **THEN** the others get a new backup, and the command names the damaged one and fails

#### Scenario: Interrupted write
- **WHEN** the application was killed while it wrote to a collection, or the journal of a collection names a stored backup
- **THEN** all stored backups stay, and the command names this collection and fails until a browser or `backup` opens it

#### Scenario: Missing collection
- **WHEN** the directory contains the backup of a collection whose file is missing
- **THEN** the command names this collection, keeps its backups, and fails

### Requirement: Deletion of old backups
`backup-all` SHALL delete a stored backup once the next one of this collection, or the deletion by its owner, is older than 30 days, or than another positive number of days that the operator chose.
The newest backup of a collection that isn’t deleted therefore stays.
It MUST do this only after it stored a new backup of this collection or found that its owner deleted it.
It also deletes incomplete files of this age, and MUST NOT change any file whose name differs from those that it gives.

#### Scenario: Old backup
- **WHEN** the operator runs `backup-all`, and the backups of a collection are 32, 31, and 29 days old
- **THEN** the oldest one is deleted, and the others stay

#### Scenario: Backup after a long pause
- **WHEN** the only backup of a collection is 60 days old, and the operator runs `backup-all`
- **THEN** both backups stay

#### Scenario: Collection deleted by its owner
- **WHEN** the owner deleted a collection yesterday, and its only backup is 31 days old
- **THEN** the backup stays, and a run 31 days later deletes it

### Requirement: Old backups despite a wrong clock
Each run of `backup-all` SHALL delete at most two backups of a collection, the oldest first, so that a run with a wrong clock can’t cost more.
A lower number of days therefore takes effect over several runs.
If a backup or the deletion of the collection is from the future, or a backup is newer than this deletion, the clock is or was wrong.
The command MUST then delete no backup of this collection, say how to correct the wrong time, and fail.

#### Scenario: Clock that jumps ahead
- **WHEN** the clock is a year ahead during one run
- **THEN** this run deletes the two oldest backups of each collection, and once the clock is right again, the next one deletes nothing and reports the wrong time

#### Scenario: Deletion with a wrong time
- **WHEN** the clock was wrong when the owner deleted a collection, and the operator follows the message of `backup-all`
- **THEN** the next run succeeds, and the last backup stays for 30 more days

### Requirement: Time of a deletion
The time of a deletion SHALL be that of the last change of the collection’s file, which no command changes afterward unless it removes or replaces the file.
A deletion is from the future if it is later than the end of the attempt to back up the collection, because this attempt can wait for the deletion.

#### Scenario: Deletion during a run
- **WHEN** the owner deletes a collection while `backup-all` waits for it
- **THEN** its last backup stays, and the command succeeds

### Requirement: Restore in one step
A restore SHALL read a backup from standard input, check a copy of it, and only then replace the collection in one step.
It MUST refuse to read from a terminal or a closed input, and names the restored collection after a success.
After a success, the collection is the backup, and after an error or an interruption at any point, it MUST be the backup, as it was before, or still missing.
After a power loss, this holds only as far as the file system keeps the order of synchronized changes.

#### Scenario: Restore a backup
- **WHEN** the operator restores a backup
- **THEN** the collection contains the articles, grant hashes, and grant metadata from the time of the backup

#### Scenario: Interrupted restore
- **WHEN** a restore is ended after any of its steps
- **THEN** the collection opens with either all of its previous contents or all those of the backup, and the next restore succeeds

#### Scenario: Damaged backup
- **WHEN** the operator restores a backup that is incomplete or fails the integrity check
- **THEN** the command fails, and the stored collection is unchanged

### Requirement: Stored collection before a restore
A restore SHALL let SQLite undo an interrupted transaction of the stored collection, and then remove its remaining journals, also if the collection has no file, because SQLite would apply them to the restored one.
It MUST stop before that if another program has locked the collection, if the file can’t be written, or if it can’t be read for another reason than damage.
It doesn’t notice a program without a lock.
A damaged collection can be replaced, but the attempt to recover it may change it.

#### Scenario: Restore after an interrupted write
- **WHEN** the operator restores a backup over a file whose last write was interrupted and left a journal
- **THEN** the restored collection has the contents of the backup

#### Scenario: Collection in use by another program
- **WHEN** another program reads the stored collection in a transaction while the operator restores a backup of it
- **THEN** the command fails with a message that the collection is in use, and the stored collection is unchanged

### Requirement: Replacement only on request
The identity in a backup SHALL determine which collection a restore creates or replaces.
If this collection already has a file, the restore MUST refuse and name the collection, unless the operator asks to replace the collection with this identifier.
With this request, it MUST refuse the backup of any other collection, and a missing file is no error.

#### Scenario: Backup of a stored collection
- **WHEN** the operator restores the backup of a stored collection without asking for a replacement
- **THEN** the command names this collection and leaves it unchanged

### Requirement: Restore only the known schema
Before a restore reads a table of a backup or checks its integrity, it SHALL refuse a backup whose text encoding or schema objects, with their SQL, differ from those of a new collection, since SQLite would run a foreign view, trigger, or virtual table with the queries of the application.
Until somebody depends on stored collections, the schema may change without a new version, and a restore then refuses earlier backups.
Afterward, a version MUST keep its schema and accept its earlier backups.

#### Scenario: A view in place of a table
- **WHEN** the operator restores a file in which `article` is a view
- **THEN** the command refuses it and leaves the stored collections unchanged

### Requirement: Restore only usable grants
A restore MUST refuse a backup without exactly one owner grant, because the collection would count as deleted or damaged.
It MUST also refuse one in which a link isn’t one level deeper than the one it comes from, because the owner might be unable to delete the collection.

#### Scenario: Copy of a deleted collection
- **WHEN** the operator restores a copy of the file of a collection that its owner deleted
- **THEN** the command refuses it and leaves the stored collections unchanged

### Requirement: Move to another server
A restore SHALL create the file of a collection that the data directory doesn’t contain.
The links keep their secrets, permissions, and deadlines, and work with the public origin of the new server.
Operator guidance SHALL state that the old server accepts these links, also after a revocation or an opening on the new one, until the file is out of its collections directory, and keep the old application stopped from the backup until then.

#### Scenario: Restore on another server
- **WHEN** the operator restores a backup on another server and opens the owner URL with the public origin of this server
- **THEN** the page shows the articles of the backup

#### Scenario: Revocation after a move
- **WHEN** a link is revoked on the new server while the old server still has its copy
- **THEN** the old server still accepts the link

### Requirement: Restored backups can restore revoked authority
A restored collection SHALL accept the links from the time of the backup, also those that were revoked later, unless they have expired.
Preventing this needs external trusted state that the design does not supply.
Operator guidance SHALL state this, what a backup contains, and how long to keep it, and show how to stop the application, back up the present collection, replace it, and start the application again.

#### Scenario: Restore after revocation
- **WHEN** a backup taken before a revocation is restored
- **THEN** the revoked link works again

### Requirement: Restored one-time links and additions
In a restored collection, a one-time link that was opened after the backup SHALL be unopened again at the sent URL, while the new URL doesn’t work, and a link with limited additions has as many left as at the time of the backup.
Preventing this needs external trusted state, as for revoked links, and operator guidance SHALL state it.

#### Scenario: Restore after an opening
- **WHEN** a backup taken before the opening of a one-time link is restored
- **THEN** the list shows the link as not opened, and whoever has the sent URL can open it

### Requirement: Article-only export
An export SHALL write all articles of one collection, in the state between two transactions, to standard output as a file that browsers and bookmark managers can import.
It contains the title, the URL, the tags, the read state, and the time of the addition in whole seconds of each article, unread and read ones in two folders and the newest first.
It MUST NOT contain anything about grants, or the identifiers of the collection and its articles.
Not every program keeps the folders and the tags.

#### Scenario: Export a collection
- **WHEN** the operator exports the articles of a collection that the application is using
- **THEN** the export contains every article that was stored before the command started, and nothing about the grants of the collection

#### Scenario: Collection without articles
- **WHEN** the operator exports a new collection
- **THEN** the export is a file without bookmarks

### Requirement: Complete exports
Before its first output, an export SHALL check a copy of the collection like a backup does and validate every article, and fail without output if one of these fails, so that no article is missing without a message.
If its output fails, it MUST end with a failing status, because a program may import an incomplete file without noticing.
Eselsohr can’t import an export.

#### Scenario: Deleted collection
- **WHEN** the operator exports a collection that its owner deleted
- **THEN** the command fails, says that the collection has no owner link, and writes nothing to standard output

#### Scenario: Malformed article
- **WHEN** one of the stored articles can’t be decoded
- **THEN** the command fails and writes nothing to standard output

### Requirement: Texts in an export
The texts of an article MUST NOT add another bookmark, a folder, or other markup to an export.

#### Scenario: Text that looks like markup
- **WHEN** the title of an article contains HTML that ends its bookmark and begins another one
- **THEN** the export contains one bookmark for this article, whose title is this text

### Requirement: Root reset
An operator command SHALL revoke every grant of a collection, also malformed ones, and issue a new root grant in the same transaction, with the write settings of protected operations.
It shows the new owner URL once on standard output, while storage MUST keep only the hash of its secret, and the articles stay unchanged.
It MUST refuse a collection without exactly one root grant, because it was deleted or damaged.
Operator guidance SHALL state that this also ends shared links.

#### Scenario: Deleted collection
- **WHEN** the operator resets the root of a collection that its owner deleted
- **THEN** the command fails, prints no URL, and leaves the file unchanged

#### Scenario: Malformed owner grant
- **WHEN** the operator resets the root of a collection whose only root grant is malformed
- **THEN** the command prints a new owner URL, which grants full access

### Requirement: Previous links after a reset
Once a reset commits, the previous owner URL and all its descendants MUST stop authorizing access, also in an application that is running, while an operation ordered before may still finish.
If the new URL can’t be written, or if it is unknown whether the reset committed, the command SHALL fail and say that the previous links have or may have ended and that another reset issues a new URL.
Operator guidance SHALL ask the operator to recognize the owner by other means than a link.

#### Scenario: Reset a lost owner link
- **WHEN** the operator resets the root of a collection while the application runs
- **THEN** the previous owner URL and all its descendants are denied without a restart, and the new URL shows the articles

#### Scenario: Interrupted reset
- **WHEN** a reset fails or is interrupted before it commits
- **THEN** the previous links still work

#### Scenario: Error at the end of the commit
- **WHEN** the file system reports an error after the change is stored
- **THEN** the command fails with a message that the previous links may have ended

### Requirement: Deleted-file cleanup
The command `cleanup` SHALL hold the lock alone, and remove the files of deleted collections and what interrupted backups and restores left beside them.
It SHALL let SQLite undo an interrupted transaction first, and only remove a file that then has the identity in its name, neither articles nor grants, and passes every other check of a restore.
Other collections keep their contents, and the command MUST name those that it can’t check, and fail at the end.

#### Scenario: Collection deleted by its owner
- **WHEN** cleanup finds the file of a collection that its owner deleted
- **THEN** it removes the file and names the collection

#### Scenario: Interrupted deletion
- **WHEN** cleanup finds a file whose deletion was interrupted before it committed and left a journal
- **THEN** the collection has its articles and grants again, and its file stays

#### Scenario: Damaged collection
- **WHEN** cleanup finds a file that is empty, fails the integrity check, or stores articles but no grant
- **THEN** it reports the collection, leaves the file unchanged, and removes the files of other deleted collections

### Requirement: Files of collections with stored backups
If the operator names the directory of the stored backups, `cleanup` SHALL keep the file of a deleted collection as long as this directory contains a backup of it, also an incomplete one, because `backup-all` needs the time of its deletion and reports backups without a file.
If this directory can’t be read, the command MUST remove nothing.
The command on NixOS SHALL name the directory of the daily backups, which it can read but not change.

#### Scenario: Deleted collection with a backup
- **WHEN** the operator runs `cleanup` with this directory before `backup-all` has deleted the last backup of a deleted collection
- **THEN** the file stays, the command asks for another cleanup later, and later runs of `backup-all` succeed

#### Scenario: Deleted collection without a backup
- **WHEN** the operator runs `cleanup` again after `backup-all` has deleted the last backup
- **THEN** the file is removed, and later runs of `backup-all` succeed

#### Scenario: Missing directory with the container
- **WHEN** the operator runs the documented command for the container while the directory of the backups is missing
- **THEN** the second container doesn’t start, and nothing is removed

### Requirement: Commands of a deployed application
The NixOS module SHALL install commands that back up, restore, and export a collection, reset its owner, and clean up, which only root can run, with the user, the configuration, and the restrictions of the service.
The container image SHALL allow the same in the running container, or in a second one with its volume if a command needs the lock alone.
Input and output MUST NOT appear in the journal or a container’s log, and a failure MUST reach the operator with its message and a failing status.

#### Scenario: Backup and export
- **WHEN** the operator backs up or exports a collection while the service or the container runs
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

### Requirement: Scheduled backups
The NixOS module SHALL offer an option, off by default, that runs `backup-all` every day with the user and the restrictions of the service, and another one for the number of days.
The service and its other commands MUST NOT have access to the stored backups, except that the cleanup can read them.
A run that fails or doesn’t end MUST appear as a failed unit, and the journal MUST NOT contain articles.
Operator guidance SHALL show how to do the same with the container and the executable.

#### Scenario: Daily backup on NixOS
- **WHEN** the operator turns the option on
- **THEN** a timer stores backups of all collections, and catches up on a run during which the machine was off

#### Scenario: Backups of the service
- **WHEN** the service tries to read the directory with the backups
- **THEN** the operating system denies it

#### Scenario: Container
- **WHEN** the operator runs `backup-all` in a second container with the volume of the first and a directory for the backups
- **THEN** this directory contains a backup of each collection, and the first container can’t access it
