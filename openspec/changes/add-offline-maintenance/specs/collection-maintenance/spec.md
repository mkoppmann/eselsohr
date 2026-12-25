## Purpose

Defines how an operator maintains collection files with commands of the executable: backups and restores, article-only exports, root reset, and cleanup of deleted collection files, and how these commands and the running application stay out of each other’s way.

## ADDED Requirements

### Requirement: Lock of the collections directory
Every command that opens collection files, including the server, SHALL lock the collections directory before it opens one and hold this lock until it ends.
A command that replaces or removes stored collections MUST hold the lock alone, and all others share it.
A command that doesn’t get the lock MUST end with a failing status and a message, without waiting, listening, or changing a collection.
The operating system releases the lock when the process ends, whatever the reason.
The lock only binds these commands on one machine, and neither other programs nor versions of Eselsohr that don’t know it.
Every one of these commands MUST refuse to run if its user doesn’t own the collections directory, because the service couldn’t open the files that it creates.

#### Scenario: Restore while the application runs
- **WHEN** the operator starts a restore or a cleanup while the server runs on the same collections directory
- **THEN** the command fails, and every collection file is unchanged

#### Scenario: Application starts during a restore
- **WHEN** the server starts while a restore holds the lock
- **THEN** it ends with a failing status before it listens or opens a collection

#### Scenario: Killed command
- **WHEN** a command that holds the lock is killed
- **THEN** the next command gets the lock without any repair

#### Scenario: Command of another user
- **WHEN** root runs a command on a collections directory that belongs to the user of the service
- **THEN** the command fails and creates no file

#### Scenario: Two data directories with the same collections
- **WHEN** the `collections` directories of two data directories are links to the same directory
- **THEN** a command for one of them excludes those for the other

### Requirement: Commands for the running application
Backup, export, and root reset SHALL work while the application runs, and leave it and its other collections usable.
Backup and export MUST hold a lock of the stored collection only while they read it, and never while they check the result or wait for their output.
If the application blocks the collection, a command waits for a limited time and then fails without output or changes.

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

#### Scenario: Renamed collection file
- **WHEN** the operator backs up a collection whose file stores the identity of another one
- **THEN** the command fails without output

### Requirement: Other schema versions are refused
Maintenance commands SHALL refuse collection files and backups with another schema version than the current one and MUST leave the stored files unchanged.
Only a restore that the operator asks to replace a collection also replaces a stored file with another version, because this is the way back to an earlier version of Eselsohr.
No command migrates a file.

#### Scenario: File from a newer version
- **WHEN** the operator runs a maintenance command other than a restore on a file whose schema version is newer than the application supports
- **THEN** the command refuses and leaves the file unchanged

#### Scenario: Return to an earlier version
- **WHEN** the stored file has a newer schema version, and the operator asks an earlier version of Eselsohr to replace the collection with a backup from before the change
- **THEN** the collection is the backup

### Requirement: Consistent backups
A backup SHALL write a complete copy of one collection to standard output, including grant hashes and grant metadata, in the state between two transactions.
It MUST NOT contain recoverable bearer URLs, or anything of articles and grants that were deleted before.
Before its first output, the command SHALL check the copy like a restore does, and fail without output if the check fails, so that every complete backup can be restored.
The check doesn’t decode articles and grants, so a malformed one is backed up and restored like every other row.
It MUST refuse to write to a terminal, and MUST NOT change the articles and grants of the stored collection.
Its file only changes where SQLite does this for every program that opens it: it undoes an interrupted transaction, and moves a write-ahead log, which Eselsohr doesn’t create, into the file.
Operator guidance MUST NOT offer copying the file of a collection in use as a backup.

#### Scenario: Backup while articles change
- **WHEN** the operator backs up a collection to which the application adds articles at the same time
- **THEN** the backup can be restored and contains every article that was stored before the command started

#### Scenario: Backup after a deletion
- **WHEN** the operator backs up a collection from which an article was deleted
- **THEN** the title, the URL, and the tags of this article are nowhere in the backup

#### Scenario: Damaged collection
- **WHEN** the operator backs up a collection that fails the integrity check, whose file lacks its last bytes, or whose owner deleted it
- **THEN** the command fails and writes nothing to standard output

### Requirement: Interrupted backups
A backup that is interrupted, or whose output fails, SHALL end with a failing status if it still can, and its incomplete output MUST be refused by a restore.
It leaves no contents of the collection in another file of the data directory.

#### Scenario: Full destination
- **WHEN** the output of a backup goes to a full disk
- **THEN** the command fails, and a restore refuses the incomplete file

#### Scenario: Killed backup
- **WHEN** a backup is killed while it writes its output
- **THEN** the collections directory contains no copy of the collection

### Requirement: Backups of a deployed application
The NixOS module SHALL install a command with which root backs up a collection as the user of the service, with its configuration and restrictions, and the container image SHALL allow an operator to do this in the running container.
The backup MUST only appear on the standard output of the command, not in the journal or the log of the container.
A failure MUST reach the operator with its message and a failing status.
Operator guidance SHALL state what a backup contains and how long to keep it.

#### Scenario: Backup on NixOS
- **WHEN** root runs the command while the service is running
- **THEN** its output is a backup with the articles of the collection, and the journal contains none of them

#### Scenario: Backup in the running container
- **WHEN** the operator executes `eselsohr-v2 backup` in the running container
- **THEN** its output is a backup with the articles of the collection, and the log of the container contains none of them

#### Scenario: Unprivileged user
- **WHEN** another user of the server runs the command of the module
- **THEN** the command fails without a backup

### Requirement: Stored backups
The command `backup-all` SHALL store a backup of every collection in an existing directory that the operator names, in a new file that only its user can read.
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

#### Scenario: Backups that fail for weeks
- **WHEN** all backups of a collection are older than 30 days, and the new one fails
- **THEN** all of them stay

#### Scenario: Collection deleted by its owner
- **WHEN** the owner deleted a collection yesterday, and its only backup is 31 days old
- **THEN** the backup stays, and a run 31 days later deletes it

#### Scenario: Other files in the directory
- **WHEN** the directory contains files that `backup-all` didn’t name, such as `COLLECTION.sqlite`, however old they are
- **THEN** they stay unchanged

### Requirement: Old backups despite a wrong clock
Each run of `backup-all` SHALL delete at most two backups of a collection, the oldest first, so that a run with a wrong clock can’t cost more.
A lower number of days therefore takes effect over several runs.
If a backup or the deletion of the collection is from the future, or a backup is newer than this deletion, the clock is or was wrong, so the command MUST delete no backup of this collection, report this, and fail.

#### Scenario: Clock that jumps ahead
- **WHEN** the clock is a year ahead during one run
- **THEN** this run deletes the two oldest backups of each collection, and once the clock is right again, the next one deletes nothing and reports the wrong clock

#### Scenario: Deletion while the clock was behind
- **WHEN** the file of a deleted collection last changed before its newest backup
- **THEN** all its backups stay, and the command reports the wrong clock

### Requirement: Scheduled backups of a deployed application
The NixOS module SHALL offer an option that runs `backup-all` every day, and one for the number of days, with the user and the restrictions of the service.
It is off by default.
The service and the other commands MUST NOT have access to the stored backups, except that `eselsohr-cleanup` can read them.
A run that fails or doesn’t end MUST appear as a failed unit, and the articles MUST NOT reach the journal.
Operator guidance SHALL show how to run the same command with the container and with the executable.

#### Scenario: Daily backup on NixOS
- **WHEN** the operator turns the option on
- **THEN** a timer stores backups of all collections, and catches up on a run during which the machine was off

#### Scenario: Backups of the service
- **WHEN** the service tries to read the directory with the backups
- **THEN** the operating system denies it

#### Scenario: Container
- **WHEN** the operator runs `backup-all` in a second container with the volume of the first and a directory for the backups
- **THEN** this directory contains a backup of each collection, and the first container can’t access it

### Requirement: Restore in one step
A restore SHALL read a backup from standard input, check a copy of it, and only then replace the collection in one step.
It MUST refuse to read from a terminal or a closed input, and names the restored collection after a success.
After an error or an interruption at any point, the collection is either as it was before, or no file if there was none, or the complete backup; after a success, it is the backup.
It SHALL first let SQLite recover an interrupted transaction of the stored collection, because SQLite would otherwise apply the leftover journal to the restored file.
It then removes every journal that remains, also one without its collection, and MUST stop before that if another program has locked the stored collection, or if it can’t be read for another reason than damage, or can’t be written.
A program that has the file open without a lock of SQLite isn’t noticed.
A stored collection that is damaged can be replaced too, although the attempt to recover it may change it.
After a power loss, this holds only as far as the file system keeps the order of synchronized changes.

#### Scenario: Restore a backup
- **WHEN** the operator restores a backup
- **THEN** the collection contains the articles, grant hashes, and grant metadata from the time of the backup

#### Scenario: Restore after an interrupted write
- **WHEN** the operator restores a backup over a file whose last write was interrupted and left a journal
- **THEN** the restored collection has the contents of the backup

#### Scenario: Interrupted restore
- **WHEN** a restore is ended after any of its steps
- **THEN** the collection opens with either all of its previous contents or all those of the backup, and the next restore succeeds

#### Scenario: Damaged backup
- **WHEN** the operator restores a backup that is incomplete or fails the integrity check
- **THEN** the command fails, and the stored collection is unchanged

#### Scenario: Collection in use by another program
- **WHEN** another program reads the stored collection in a transaction while the operator restores a backup of it
- **THEN** the command fails with a message that the collection is in use, and the stored collection is unchanged

### Requirement: Restore only the known schema
After the schema version, a restore SHALL compare the text encoding and the schema objects of the backup, with their SQL, with those of a new collection, before it reads a table or checks the integrity.
It MUST refuse a backup that differs, since SQLite would run a foreign view, trigger, or virtual table with the queries of the application.
It MUST also refuse a backup without exactly one owner grant, because the restored collection would count as deleted or damaged, and one in which a link isn’t one level deeper than the one it comes from, because its owner might be unable to delete it.
Once somebody depends on stored collections, the schema of a version MUST stay the same, so that a later build with this version accepts their backups.
Until then, the schema of version 1 may change, and a restore refuses the backups from before the change.

#### Scenario: A view in place of a table
- **WHEN** the operator restores a file in which `article` is a view
- **THEN** the command refuses it and leaves the stored collections unchanged

#### Scenario: Backup of an earlier build
- **WHEN** the operator restores a backup that an earlier build made with the same schema
- **THEN** the restore accepts it

### Requirement: Move to another server
A restore SHALL also accept a data directory without a file for the collection of the backup, and create this file, readable and writable by its owner alone.
The identity in the backup determines the collection.
If this collection already has a file, the restore MUST refuse and name the collection, unless the operator explicitly asks to replace the collection with this identifier.
With this request, it MUST refuse the backup of any other collection, and a missing file is no error.
The restored links keep their secrets, permissions, and deadlines, and work with the public origin of the new server.
Operator guidance SHALL state that the old server keeps accepting these links until the operator takes the file out of its collections directory, also after they are revoked on the new server.

#### Scenario: Restore on another server
- **WHEN** the operator restores a backup in the data directory of another server and opens the owner URL with the public origin of this server
- **THEN** the page shows the articles of the backup

#### Scenario: Backup of a stored collection
- **WHEN** the operator restores a backup without asking for a replacement, and the data directory contains a collection with the identity in the backup
- **THEN** the command names this collection and leaves it unchanged

#### Scenario: Backup of another collection
- **WHEN** the operator asks to replace one collection, and the backup contains the identity of another one
- **THEN** the command fails and leaves both unchanged

#### Scenario: Revocation after a move
- **WHEN** a link is revoked on the new server while the old server still has its copy
- **THEN** the old server still accepts the link, as the operator guidance states

### Requirement: Restores of a deployed application
The NixOS module SHALL install a command with which root restores a backup as the user of the service, with its configuration and restrictions, and the container image SHALL allow an operator to do this in a second container with the same volume.
Both work before the application has started for the first time, and are refused while it runs.
The restored file MUST belong to the user of the application, and the backup MUST NOT appear in the journal or the log of a container.
A failure MUST reach the operator with its message and a failing status.
Operator guidance SHALL show how to stop the application, back up the present collection, replace it, and start the application again, and how to move a collection to another server, where the old application stays stopped from the backup until its file is out of the collections directory.

#### Scenario: Restore on NixOS
- **WHEN** root stops the service, restores a backup with the command, and starts the service again
- **THEN** the owner URL shows the articles of the backup, and the journal contains none of them

#### Scenario: Restore in a second container
- **WHEN** the operator stops the container, restores a backup with a second one that uses the same volume, and starts the application again
- **THEN** the owner URL shows the articles of the backup, and none that were added afterward

#### Scenario: Restore beside the running application
- **WHEN** the operator restores a backup while the service or the first container runs
- **THEN** the command fails with a message that the application has to be stopped, and the collection is unchanged

#### Scenario: Restore on a new server
- **WHEN** the operator restores a backup before the application has started there for the first time
- **THEN** the owner URL shows the articles of the backup after the start

#### Scenario: Unprivileged user
- **WHEN** another user of the server runs the command of the module
- **THEN** the command fails, and every collection is unchanged

### Requirement: Article-only export
An article-only export SHALL write all articles of one collection, in the state between two transactions, to standard output as a file that browsers and bookmark managers can import.
It contains the title, the URL, the tags, the read state, and the time of the addition in whole seconds of each article, with the unread and the read articles in two folders and the newest first.
It MUST exclude grant hashes, grant metadata, and the identifiers of the collection, its articles, and its grants.
The texts of an article MUST NOT add another bookmark, a folder, or other markup to the file.
Before its first output, the command SHALL check a copy of the collection like a backup does and validate every article, and fail without output if one of these fails, so that no article is missing without a message.
If its output fails, it ends with a failing status, because a program may import an incomplete file without noticing.
It MUST NOT change the articles and grants of the stored collection.
Eselsohr doesn’t read an export back, and which programs keep the folders and the tags is up to them.

#### Scenario: Export a collection
- **WHEN** the operator exports the articles of a collection that the application is using
- **THEN** the export contains every article that was stored before the command started, and nothing about the grants of the collection

#### Scenario: Text that looks like markup
- **WHEN** the title of an article contains HTML that ends its bookmark and begins another one
- **THEN** the export contains one bookmark for this article, whose title is this text

#### Scenario: Collection without articles
- **WHEN** the operator exports a new collection
- **THEN** the export is a file without bookmarks

#### Scenario: Deleted collection
- **WHEN** the operator exports a collection that its owner deleted
- **THEN** the command fails, says that the collection has no owner link, and writes nothing to standard output

#### Scenario: Malformed article
- **WHEN** one of the stored articles can’t be decoded
- **THEN** the command fails and writes nothing to standard output

### Requirement: Exports of a deployed application
The NixOS module SHALL install a command with which root exports the articles of a collection as the user of the service, with its configuration and restrictions, and the container image SHALL allow an operator to do this in the running container.
The export MUST only appear on the standard output of the command, not in the journal or the log of the container.
A failure MUST reach the operator with its message and a failing status.

#### Scenario: Export on NixOS
- **WHEN** root runs the command while the service is running
- **THEN** its output is an export with the articles of the collection, and the journal contains none of them

#### Scenario: Export in the running container
- **WHEN** the operator executes `eselsohr-v2 export` in the running container
- **THEN** its output is an export with the articles of the collection, and the log of the container contains none of them

### Requirement: Root reset
An operator command SHALL revoke every grant of a collection, also malformed ones, and issue a new root grant, whose owner URL it shows once on standard output.
Storage MUST keep only the hash of the new secret, and the articles stay unchanged.
Once the reset commits, the previous owner URL and all its descendants MUST stop authorizing access, also in an application that is running; an operation ordered before may still finish.
The revocation and the new root commit together, with the write settings of protected operations, and a reset MUST refuse a collection without exactly one root grant, because it was deleted or damaged.
If the URL can’t be written to standard output, or if it is unknown whether the reset committed, the command SHALL fail and say that the previous links have or may have ended and that another reset issues a new URL.

#### Scenario: Reset a lost owner link
- **WHEN** the operator resets the root of a collection while the application runs
- **THEN** the previous owner URL and all its descendants are denied without a restart, and the new URL shows the articles

#### Scenario: Deleted collection
- **WHEN** the operator resets the root of a collection that its owner deleted
- **THEN** the command fails, prints no URL, and leaves the file unchanged

#### Scenario: Malformed owner grant
- **WHEN** the operator resets the root of a collection whose only root grant is malformed
- **THEN** the command prints a new owner URL, which grants full access

#### Scenario: Interrupted reset
- **WHEN** a reset fails or is interrupted before it commits
- **THEN** the previous links still work

#### Scenario: Error at the end of the commit
- **WHEN** the file system reports an error after the change is stored
- **THEN** the command fails with a message that the previous links may have ended

### Requirement: Reset of a deployed application
The NixOS module SHALL install a command with which root resets the owner of a collection as the user of the service, and the container image SHALL allow this in the running container.
The new owner URL MUST NOT appear in the journal or the log of the container.
Operator guidance SHALL ask the operator to recognize the owner by other means than a link, and state that a reset also ends shared links and that restoring an earlier backup brings the previous links back.

#### Scenario: Reset on NixOS
- **WHEN** root runs the command while the service is running
- **THEN** the service denies the previous owner URL, and the journal doesn’t contain the new one

#### Scenario: Reset in the running container
- **WHEN** the operator executes `eselsohr-v2 reset-owner` in the running container
- **THEN** the application denies the previous owner URL, and the log of the container doesn’t contain the new one

#### Scenario: Unprivileged user
- **WHEN** another user of the server runs the command of the module
- **THEN** the command fails, and every link still works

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
If the operator names the directory of the stored backups, `cleanup` SHALL keep the file of a deleted collection as long as this directory contains a backup of it, because `backup-all` needs the time of its deletion and reports backups without a file.
If this directory can’t be read, the command MUST remove nothing.

#### Scenario: Deleted collection with a backup
- **WHEN** the operator runs `cleanup` with this directory before `backup-all` has deleted the last backup of a deleted collection
- **THEN** the file stays, and later runs of `backup-all` succeed

#### Scenario: Deleted collection without a backup
- **WHEN** the operator runs `cleanup` again after `backup-all` has deleted the last backup
- **THEN** the file is removed, and later runs of `backup-all` succeed

### Requirement: Cleanup of a deployed application
The NixOS module SHALL install a command with which root runs `cleanup` as the user of the service, with its configuration and restrictions, and the container image SHALL allow an operator to do this in a second container with the same volume.
The command on NixOS SHALL name the directory of the daily backups, which it can read but not change.

#### Scenario: Cleanup on NixOS
- **WHEN** root runs `eselsohr-cleanup` while the service is stopped
- **THEN** it keeps the files of deleted collections that still have backups, and removes the others

#### Scenario: Cleanup with the container
- **WHEN** the operator stops the container and runs `cleanup` in a second one, as the README describes
- **THEN** it keeps the files of deleted collections that still have backups, and removes the others

#### Scenario: Missing directory of the backups
- **WHEN** the operator does the same while the directory of the backups is missing
- **THEN** the second container doesn’t start, and nothing is removed

### Requirement: Other collections remain unchanged
Maintenance of one collection SHALL leave every other collection file unchanged, including collections that reuse the same article or grant IDs.

#### Scenario: Neighbor of a maintained collection
- **WHEN** the operator backs up, restores, or resets one collection
- **THEN** the bytes of every other collection file are unchanged

### Requirement: Restored backups can restore revoked authority
Operator guidance SHALL state that restoring an old backup can restore formerly revoked grants, and that deleting a collection does not erase its backups.
Preventing this rollback needs external trusted state that the design does not supply.

#### Scenario: Restore after revocation
- **WHEN** a backup taken before a revocation is restored
- **THEN** the revoked grant authorizes access again, as the operator guidance states
