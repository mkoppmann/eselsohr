# Design

## Context

Each collection is one SQLite file, `data/collections/<collection-id>.sqlite`; see [collection storage](../../specs/collection-storage/spec.md).
Its schema version is stored in SQLite’s `user_version`, and opening accepts only version 1, rejecting zero, negative, and newer versions without initializing or migrating the file.
Initialization installs the schema and identity atomically into an already-open empty database, without creating a file or root grant.
Writes require existing DELETE journaling, and the adapter never converts journal modes.
Initial deployment supports one application process per data directory.

No central index is needed for normal requests: the capability carries the public locator.
The operator CLI can enumerate files for explicitly requested maintenance.
This avoids an extra schema, central bearer store, and cross-file transaction protocol, but does not remove the runtime’s authority over the data directory.

SQLite’s locks order the transactions of several processes, but they don’t protect a file that is replaced or removed.
A process that opened a collection before a restore renamed another file over it still reads the old one, but looks for a journal by its name.
In a trial with the bundled SQLite, such a late reader took the journal of a write in progress for its own and removed it, and the restored collection was damaged once this write was interrupted.

## Goals / Non-Goals

**Goals:**

- Maintenance that preserves collection boundaries and fails without partial changes.
- Backups that need no pause of the application and that a restore accepts.
- Honest operator guidance about what backups and restores can and cannot undo.

**Non-Goals:**

- Scanning every database during a request.
- Protection against restored backups, which would need external trusted state.
- Protection against other programs that open or replace the files of collections.
- Protection of the stored backups against whoever controls the service, which needs a copy on another machine.

## Decisions

### One lock for the collections directory

Every command that opens collection files first locks the file `lock` in the collections directory and holds this lock until it ends.
The server and the commands that only use transactions of SQLite share the lock, and a command that replaces or removes stored collections holds it alone:

| Lock | Commands | Reason |
| --- | --- | --- |
| Shared | `serve`, `create-collection`, backups, export, root reset | SQLite orders their transactions, and a new collection gets a name that no other file has. |
| Alone | restore, cleanup, and a later migration | A process that opened the previous file would damage the new one. |

No command releases its lock itself, because the server doesn’t wait for its last requests when a signal stops it, and these can still write to a collection until the process has ended.

A command that doesn’t get the lock fails at once with a message.
Waiting would leave a server that seems to start but doesn’t answer, whereas systemd starts a failed one again after some seconds.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Mechanism | `hTryLock` of `base`; `flock` or `fcntl` through the FFI; a file with a process identifier; a check of the listening port | `hTryLock`, which is shared or exclusive, never waits, and needs no dependency. The operating system releases the lock when the process ends, also after SIGKILL, which leaves a file with an identifier behind. The rules for modules forbid the FFI. |
| Place | a file in the collections directory; one in the data directory; the directory itself | In the collections directory, since two data directories can link to the same one. `base` can’t lock a directory. |
| Range | all collections; one lock for each | All. Restores and cleanups are rare and short, and a server would have to hold a lock for each collection that it might open. The cost is that all collections pause for the restore of one. |
| Second server | allowed as before; refused | Allowed. SQLite also orders the transactions of two servers, although only one is supported. |

The first command creates the lock file, empty and with mode 0600, and none removes it, because a command that then creates a new one would hold another lock.
A later version of Eselsohr has to use the same file and the same kind of lock, or it wouldn’t notice that this version is still running.
The lock therefore has to be part of the first version that is deployed, before any command needs it alone.

Every command refuses to run if its user doesn’t own the collections directory.
Files belong to the user of the command and are closed to everyone else, so a restore as root would otherwise succeed and leave a collection, or the lock file, that the service can’t open.

Functions that replace or remove stored collections take a value that only the exclusive lock provides, so forgetting the lock doesn’t compile.

The lock binds only Eselsohr’s own commands on the same machine.
It doesn’t stop the `sqlite3` shell, a program that copies files, or a container in another virtual machine, and it needs a file system with working locks, like SQLite itself.

### Backup

`eselsohr-v2 backup COLLECTION` writes one collection to standard output, while the application may use it.
The argument is the identifier in the name of its file.

1. It creates an empty file with mode 0600 and a new name, `backup….tmp`, in the collections directory, keeps its descriptor, opens it with SQLite, and removes the name.
2. It opens the stored collection, locks it for reading, compares its identity with the argument and its length with the number of its pages, and copies it into this file through the [backup API](https://www.sqlite.org/backup.html), in one step.
3. It closes the stored collection, checks the copy, rebuilds it with `VACUUM`, and checks the result.
4. It closes SQLite’s connection to the copy, and writes the bytes from the descriptor to standard output.

SQLite neither keeps a journal for the copy, which would need the name, nor synchronizes it, since nobody needs an unfinished copy after a power loss.
`openBinaryTempFile` creates such a file, and its names let several backups run at once.

The stored collection is locked for reading only during the second step, because writes wait for every read in progress, and the output can go to a slow disk or network.
For 5,000 articles in a file of 33 MB, this step took about 25 ms, and page loads and additions beside a backup every half second took about as long as without one; for a file of 85 MB, it took 63 ms.
Since the copy has no name, an interrupted backup leaves at most an empty file, and never the articles of a collection that is deleted later.

The rebuild leaves behind whatever belongs to no row, because nobody verifies that a deletion erases everything from the stored file, and a backup gets copied to other places.
It keeps the schema and the numbers of the rows, by which the list of links is ordered.
The copy is checked before the rebuild as well, because `VACUUM` would run the definitions of a foreign schema, and repaired some of the files that were damaged for a trial without reporting it.
The length has to be compared in the stored collection, because SQLite reads the missing end of a last page as zeros and writes complete pages.
Without this comparison, a collection without its last byte gave a backup that passes every check, but changes the time of an article.
The temporary file needs as much space as the collection, and the rebuild as much memory, since SQLite would otherwise need a writable directory for another file.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Destination | standard output; a file or directory as an argument | Standard output, like the owner URL. The service on NixOS and in a container can only write to its data directory, a pipe can encrypt the backup, and Eselsohr needs no rules for names and existing files. The cost is that the shell chooses the permissions of the file, and that `>` empties an existing file before the command runs. |
| Copy | the backup API into a temporary file; the same into memory; `VACUUM INTO`; reading the file under a read lock | The backup API into a file. `direct-sqlite` can’t turn a database in memory into bytes, `VACUUM INTO` writes while it holds the lock, and closing a second descriptor of a database silently releases the locks of SQLite. |
| Deleted contents | rebuild the copy; copy all pages as they are | Rebuild. The cost is the memory and a second check; the whole backup of the 85 MB took 0.4 seconds. |
| Amount | one collection; all of them | One, since a restore also handles one. [`backup-all`](#stored-backups) covers all of them. |
| Unusable collection | fail without output; write it anyway | Fail, so that a damaged or deleted collection doesn’t replace the last good backup unnoticed. An operator can still copy a damaged file after stopping the application. |

The command refuses to write to a terminal.
It closes its output before it reports a success, because some file systems report only then that something is missing.
If the output fails, it ends with a failing status, and the incomplete file fails the check of a restore.

On NixOS, the module starts the command for root with the user and the restrictions of the service, like the one that creates collections.
Its unit has the type `oneshot`, because systemd would otherwise count a backup that it stops early as a success.

Backup and export wait up to ten seconds until they can open or read a blocked collection, instead of the half second of a request, because nobody waits for a page and a missing backup is worse than a late one.
They repeat opening and reading together, so they hold no lock of SQLite during this wait, and one free moment is enough.
They look for it every millisecond, because additions that follow each other without a pause leave the collection free only between two commits.
With a disk that was slowed down to 20 ms for each synchronization, the growing pauses of a request made a backup beside such additions wait for seconds, and these short ones for a tenth of a second.

Backups contain grant hashes and metadata; article-only exports deliberately exclude them.

### Stored backups

`eselsohr-v2 backup-all [--days DAYS] DIRECTORY` stores a backup of every collection in a directory and deletes the old ones.
The author chose such a command instead of a script that each operator copies, and 30 days are the default.

For each collection, it copies the bytes of the file to a temporary one in this directory, under the same lock as a reader of SQLite, and checks and rebuilds the copy like `backup`.
Then it creates `COLLECTION.TIME.tmp`, writes and synchronizes it, renames it to `COLLECTION.TIME.sqlite`, and synchronizes the directory.
The time is the start of the backup in UTC, such as `2026-12-25T20-14-01Z`, without colons, because some file systems forbid them.
If the second name already exists, the command stops before the rename, which would replace that file.
So two runs at the same time don’t disturb each other.

Then it deletes old backups of this collection.
A backup shows the state of the collection until the next one, so it is old once the next one is older than the chosen number of days.
The operator can then go back this far even after a long pause, and the newest backup always stays.
After the last backup of a deleted collection comes the deletion, so it goes this number of days later, because the owner could regret the deletion, or a thief of the owner link could be the reason for it.

| Danger | Rule |
| --- | --- |
| New backups fail, and the last good one gets old | It deletes nothing of a collection without a new backup. This includes a collection whose file is missing, for example because a disk isn’t mounted. |
| The clock is ahead, and every backup looks old | It deletes at most two backups of a collection in each run, the oldest first. One would not be enough to catch up after the number of days was lowered. |
| The clock was wrong before, or is behind now | If a backup or the deletion is from the future, or a backup newer than the deletion, it deletes nothing of this collection and reports it. The operator corrects a backup by moving it, and a deletion by touching the file. |
| Another directory takes the place of this one during a run | It enters the directory first, and stores and deletes the backups there until the end. |
| The application is compromised, and its files make SQLite change others, such as a journal that names a stored backup | SQLite only opens the copy. A collection with an interrupted write is reported until something else opens it, such as a browser or `backup`. |
| The directory contains other files | It only deletes files whose name is exactly one that it gives. |

The time of a backup comes from its name, because copying a file can change the time of the file.
The time of a deletion is the one at which the file of the collection last changed, since nothing writes to a deleted collection, and a later time only keeps the last backup longer.
The command compares it with the clock after the copy, because the owner can delete the collection while the command waits for it.
A collection counts as deleted if its copy passes all other checks and contains neither a grant nor an article.

Every problem is reported with the identifier of the collection and leads to a failing status, but doesn’t stop the backups of the other collections.
A collection that has backups but no file is such a problem until the operator moves or deletes these backups.
The command prints nothing else, so that a scheduler that mails its output stays silent.
An interrupted run leaves its incomplete file, which contains articles, and which is deleted after the chosen number of days, or an empty file `backup….tmp`, which stays.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Limit | age; number of backups | Age, so that it is known when deleted data is gone: after this number of days and the time between two backups. A number would need no clock, but its meaning would depend on the schedule. |
| Schedule | a timer of the operating system; the server itself | A timer. The server would need write access to the backups, and a failure would have no status. |
| Lowered number of days | delete gradually; delete all old ones at once | Gradually, because the command can’t tell this from a wrong clock. The operator can delete files by hand. |
| Protection from the application | copying the bytes; a connection that only reads; a separate process without access to the backups | Copying. Even a connection that only reads creates and deletes files beside the collection, which a link can redirect, and a separate process needs a second unit or container. The cost is that additions fail while a slow directory receives a large copy. |
| Directory | an argument; a variable `ESELSOHR_…` | An argument, because only the cleanup uses it too. |

On NixOS, the option `services.eselsohr.backup.enable` starts the command every day as the user of the service, and stores the backups in `/var/lib/eselsohr-backup`.
Only this unit can open the directory, and the [cleanup](#deleted-file-cleanup) can read it.
The service and the other commands see nothing in `/var/lib` but the data directory, because systemd can’t hide a single directory that is created after their start.
A run that takes longer than an hour is stopped and fails, since it would otherwise prevent all later ones.
Whoever controls the service for weeks can still change what the later backups contain, so a copy on another machine remains necessary.
In a container, a second one with the volume of the first and a directory for the backups does the same.

### Checking a copy

Backup, restore, and cleanup check a copy in the same way, so that every complete backup can be restored:

1. The header names a rollback journal, and the file is as long as the size and the number of its pages there say.
2. The schema version is supported.
3. The text encoding and the schema objects, with their SQL, equal those of a new collection.
4. The identity is valid, and for a backup or a cleanup the one in the name of the stored file.
5. The integrity check and the foreign-key check pass, and the entries of each index with repeated keys are in order.
6. Exactly one owner grant is stored.
7. Each other grant is one level deeper than the one it comes from.

SQLite reads the missing end of a last page as zeros, and some files without their last bytes passed the other checks with a changed article.
A collection that someone converted to a write-ahead log passes them too, but the application refuses to write to it.
The version comes before the schema, because the message should name a newer version and not a foreign schema.

SQLite runs the views, triggers, and virtual tables of a file with the queries of the application, and the integrity check calls the code of virtual tables.
A forged backup could use this to reach a defect of SQLite, or to show and change other data than the queries say.
The comparison of the schema therefore comes before anything reads a table.
It also comes before the integrity check, with which SQLite [recommends](https://www.sqlite.org/security.html) to begin for a foreign file.
From the start, SQLite checks the structure of each page that it reads.
Checking only the identity and the version was rejected, because a file in which `article` is a view passes both.
SQLite sorts texts by their stored bytes, so a file in UTF-16 would return the tags of an article in an order that the application takes for damage.
The integrity check compares neighboring entries only in tables and in unique indexes.
In other indexes, it can accept an entry in a wrong place, where the queries of the application don’t find it, so that a forged backup could hide a link from the owner’s list and from a revocation.
Rebuilding the indexes instead would change the file that was checked.
The check of the owner grant keeps a restore from replacing a collection with a deleted one.
It only counts the owner grant and doesn’t decode it, because a root reset repairs a collection whose owner grant is malformed.
The last check keeps out links below each other and long chains of links, because SQLite limits how many levels it deletes together, and the owner couldn’t delete a collection with more.

The schema to compare with comes from a new collection in memory.
Nobody depends on stored collections yet, so this schema may still change without a new version and without a migration, also after the first backup.
Earlier backups are then refused, and earlier collections have to be created again.
Once somebody depends on them, the schema of version 1 can’t change anymore, not even by an index: every change needs version 2.
A backup of version 1 belongs to the tests, so that no change goes unnoticed.
As long as version 1 may change, it is enough to delete this file, because the tests write a missing one again and fail once.

### Restore

`eselsohr-v2 restore` reads a backup from standard input, holds the lock alone, and replaces the collection by renaming a checked copy:

1. Remove the copy that an interrupted restore left behind, with any journal or write-ahead log of it.
2. Write the input to `restore.tmp` in the collections directory, readable and writable by its owner alone, check it, and synchronize it.
3. If the collection has a file, let SQLite lock it exclusively, which recovers an interrupted transaction, and close it. Stop if this fails for any other reason than a damaged file, such as another program that uses it, or if the file contains another collection.
4. Remove a journal or a write-ahead log that is still there, and synchronize the directory.
5. Rename the copy to the name of the collection, and synchronize the directory again.

The stored collection stays untouched until the whole backup was read and checked, so an input that ends early changes nothing.
After a failure, the command removes its copy.

SQLite would apply a leftover journal or write-ahead log to the restored file, and both damaged it when this was tried.
Removing the journal without the recovery would damage an intact collection if the restore stopped before the rename.
After the recovery, a journal can only remain if SQLite doesn’t need it, for example because a write was interrupted before it changed the collection.
The directory is synchronized before the rename too, because a power loss could otherwise keep the renamed file and bring the journal back.

A stored collection that is damaged beyond recovery can be replaced as well, but the attempt to recover it may change it.
Only SQLite’s own verdict counts as damage: the file is malformed or no database.
A missing permission or an error of the disk says nothing about the contents, so the restore stops, and the operator can move the file away with its journal.
It also stops at a file that it can’t write, because SQLite opens such a file only for reading, and then doesn’t notice another program that uses it.

The restore replaces a stored file with another schema version, because this is the way back to an earlier version of Eselsohr, which can’t read the file.
A stored file with the identity of another collection is kept, since it could be the only one of that collection, and the operator didn’t name it.

Another program with the file open is only noticed while SQLite holds a lock for it.
This is the case during a transaction, and with a write-ahead log all the time, but only for a connection with `locking_mode = EXCLUSIVE`; without it, a trial got the lock beside a reader.
The restore doesn’t wait for the other program, since nothing should use the collections while the application is stopped.

Overwriting the stored file through the backup API was rejected, although SQLite’s own journal would then cover an interruption, because it can’t replace a file that SQLite doesn’t recognize, and a restore is needed most for such a file.

The restore takes the identity from the backup and has no name of a file that could contradict it.
Everyone with a link to a collection knows its identity, so a forged backup could name the collection of someone else on the same server.
The restore therefore replaces a stored collection only with `--replace COLLECTION`, whose identifier has to be the one in the backup, and otherwise names the collection and stops.
An option without the identifier would only show that the operator expects to replace some collection.
The option also permits a collection without a file, because the result is the one that the operator asked for.

The command refuses a terminal as its input, and a closed standard input too.
GHC’s runtime then takes the free descriptor for its timer, and the restore would wait there for a backup forever while it holds the lock.
After a success, it prints the identifier of the collection, which matters most on a new server.

A backup also moves a collection to another server, where the restore creates the file.
Its bearers stay valid there, because their digests depend on the collection and the secret and not on the public origin, so holders only replace the origin in their links.

On NixOS, the module starts the command for root like a backup, with the file as its standard input.
In a container, `docker exec` can’t run a restore like a backup, because the container only runs as long as the application, which holds the lock.
A second container with the same volume therefore runs the command while the first one is stopped, and also makes the last backup before a move.
It needs no log, to which Docker would otherwise write this backup.
A command that also stops the service and starts it again was rejected, because it would have to decide what to start after a failure, and the operator has to know about the pause for all collections anyway.

An import of articles was rejected.
Moving a collection doesn’t need one, and each format would bring a parser for untrusted files and rules for invalid and duplicate URLs.

### What an interruption leaves behind

An interruption is an error, a full disk, a signal, or the end of the process at any point.
A power loss is covered only as far as the file system keeps the order that synchronizing asks for, which isn’t tested.

| Command | State of the collection | Other files |
| --- | --- | --- |
| Backup | unchanged | an incomplete output, which no restore accepts, and at most an empty file in the collections directory |
| Stored backups | unchanged | an incomplete file with a name of its own in the directory of the backups, which is deleted with the old ones |
| Export | unchanged | an incomplete output, which a browser may still import, and at most an empty file in the collections directory |
| Restore, before the rename | the recovered previous state, or no file if there was none | `restore.tmp` after a signal, until the next restore or cleanup |
| Restore, after the rename | the complete backup, also if the command reports that it could not synchronize the directory | none |
| Root reset | the previous owner URL works, or only the new one, never both; the new one may be stored although the command reports an error | none |
| Cleanup | every file is either removed or complete | none |

The tests stop a restore after each step, over intact, interrupted, and damaged collections.
By hand, it was also ended at each of its system calls, and each of those that read, write, or change files failed once.

### Migration waits for the second schema version

Offline migrations are agreed: a request never migrates a file, and a migration is a command of the operator.
There is only one schema version, though, so a command would have nothing to migrate, and its tests would need an invented second version.
Version 2 comes with the first change of the schema after somebody depends on stored collections.
The author decided that the change that introduces it also adds the command.
Everything that has to exist before that is part of this change: the lock, which lets the migration notice an application of this version, the check of a copy, and the refusal of other versions.

The migration then works like a restore and has the same contract after an interruption:

1. It holds the lock alone, copies the stored collection, and checks the copy against the schema of its own version.
2. It creates a new collection file with the current schema and copies the rows of articles, tags, grants, and permissions into it.
3. It checks the new file, compares the rows with the old ones, and renames it over the stored collection.

The migrated file has the schema of a new collection because it is one, and a failure can only affect a file that nobody uses yet.
The rows keep their `rowid`, which orders the list of links.
A deleted collection is migrated too, or its file would stay forever, and one that already has the new version is left as it is, so that an interrupted upgrade of several collections can be repeated.
A restore converts the backup of an older version in the same way, so backups survive an upgrade.
The operator makes a backup before the upgrade, because only this allows a return to the previous version, which refuses the new schema.

| Alternative | Reason against it |
| --- | --- |
| Steps in the stored file, in one transaction | A second mechanism with its own failures, beside the one of the restore. Rebuilding a table needs disabled foreign keys, or it deletes the rows that refer to it, and SQLite changes the stored SQL when a table is renamed. |
| A transaction for each step | A crash between two steps would leave contents that neither version describes. |
| [migrant-sqlite-simple](https://hackage.haskell.org/package/migrant-sqlite-simple) | It records steps in the stored file, which are not needed here. |
| Migration during a request | Agreed against it: opening a collection must not change it. |

### Article-only export

`eselsohr-v2 export COLLECTION` writes the articles of one collection to standard output, while the application may use it.
An export is for someone who moves to another program, so Eselsohr doesn’t read it back.
The author chose its format, the HTML file with bookmarks that browsers exchange:

```html
<DT><H3>Unread</H3>
<DL><p>
<DT><A HREF="https://example.org/fish" ADD_DATE="1766600000" TOREAD="1" TAGS="food,recipes">Fish &amp; Chips</A>
</DL><p>
```

This format has no specification, so the importers of programs were tried on Linux with an export whose titles and tags contain markup:

| Program | Read state | Tags |
| --- | --- | --- |
| Firefox 162 | as folders | kept |
| Chromium 159 | as folders | lost |
| linkding 1.47 | kept, from `TOREAD` | kept, with `-` for a space |
| Shiori 1.8 | lost, or as tags on request, from the folders | kept |

All of them kept the titles and the URLs, except that linkding refuses a URL with more than 2,048 characters.
Safari wasn’t tried.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Format | bookmarks; JSON; no export, since a backup is an SQLite file that other programs can read too | Bookmarks, because browsers and bookmark managers import them. None of them would read Eselsohr’s own JSON without a conversion. |
| Source | a checked copy, like a backup; a query in the stored collection | The copy. It reuses the lock, the wait, the checks, and the messages of a backup, so a damaged or deleted collection isn’t exported as one with fewer or no articles. The collection is also locked for a shorter time: with 50,000 articles for 0.02 instead of 0.2 seconds. The cost is the space for the copy. |
| Read state | two folders and `TOREAD`; one of them | Both, because browsers ignore the attribute, and linkding ignores the folders. |
| Malformed article | fail; leave it out with a message | Fail, like the pages and because an export for a move should be complete. Damage that leaves another valid value, such as a changed letter in a title, isn’t noticed, as in a backup. |
| Fields | title, URL, tags, read state, and time; also identifiers and revisions | No identifiers, since no other program has a use for them. The time loses its fraction of a second. |

The copy isn’t rebuilt, because only the values of its rows reach the output.

Everyone who may add articles can choose their titles, and a browser shows the file as a page if somebody opens it.
All texts are therefore escaped, and a stored URL always starts with `http:` or `https:`, so such a page runs no script.
An export may be written to a terminal, because one that uses UTF-8 finds no control characters in titles, tags, and URLs.
A title can only change the direction in which its own line is displayed.

### Root reset

`eselsohr-v2 reset-owner COLLECTION` revokes every link to a collection and prints a new owner URL.
Only the operator can do this, since whoever stole the owner link could otherwise lock the owner out.

- It is one write transaction with the settings of a protected write, so it runs beside the application.
- It requires exactly one owner grant, so it never gives an owner to a deleted collection.
- It deletes all rows with grants without decoding them, so malformed ones don’t prevent it.
- Opening the collection and starting the transaction each wait up to ten seconds, but the commit only as long as a request, because it keeps out new reads meanwhile.
- SQLite can report an error after the change is stored. The command then says that the previous links may have ended; another reset is right in both cases.

Links below the owner link end too, because somebody with a stolen owner link could have created them.
A recovery code for the owner would be another secret with all rights, which can be lost or leaked like the link.
Every holder of a link can name the collection, so the operator has to recognize the owner by other means.
`create-collection` prints the identifier of the collection, so operators can note whose it is.

### Deleted-file cleanup

The deletion by the owner removes the articles and grants in one transaction and keeps the file, as D5 in the design of [add-link-sharing-and-owner-lifecycle](../archive/2026-12-25-add-link-sharing-and-owner-lifecycle/design.md) describes.
`eselsohr-v2 cleanup [--backups DIRECTORY]` removes such files.
It holds the lock alone, so no request uses them, first removes what interrupted backups and restores left, and then handles each collection:

1. SQLite locks the file exclusively and undoes an interrupted transaction. A read that ignores the journal could take a collection for deleted although its deletion never committed.
2. The file is checked like a [copy](#checking-a-copy). It belongs to a deleted collection if it stores the identity in its name and neither a grant nor an article, and passes every other check.
3. The journals are removed before the file, so that none stays behind without it.

Nothing is synchronized.
A power loss can bring back a file, which the next cleanup removes, or the last backup without its file, which `backup-all` reports until the operator deletes it.
Every other collection keeps its file, and those that fail step 1 or 2 are reported with a failing status.
On NixOS and with the Docker command of the README, the cleanup can only read the stored backups, because SQLite acts on files that a compromised service could have written.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Stored backups of a deleted collection | `--backups`, with which the file stays until they are gone; remove the file, and let `backup-all` record the deletion beside the backups; accept backups without a file | The option. `backup-all` takes the time of the deletion from the file, and a missing one has to stay an error, because a disk that isn’t mounted looks the same. A record would need rules of its own for a wrong clock. The cost is that the operator runs the command again later. |
| Empty file | report it; remove it | Report. A creation that was killed leaves one, but so can a damaged file system, and then the operator should learn about it. |

### No central index

| Choice | Alternatives | Recommendation and cost |
| --- | --- | --- |
| Central index | No index; non-secret catalogue; global grant/secret store | No index now. Operator enumeration suffices; no cross-collection product query earns a central authority. |

A central database becomes reasonable if global search, a quota across collections, accounts, or fleet-wide atomic administration become real requirements; none are currently in scope.

### Tests

Maintenance tests use real temporary databases and stop a restore after each of its steps.
The lock is tested between processes, because the application and a command never share one.
Within one process, GHC itself refuses to open the lock file twice if one of the two handles could write, so a test there could pass without a working lock.

## Risks / Trade-offs

- [An old backup restored brings back formerly revoked grants] → Operator guidance states it; preventing rollback needs external trusted state that this small design does not supply.
- [After a move, the collection on the old server still accepts every link, also one that is revoked on the new server] → Operator guidance asks the operator to stop the old application before the backup and to move the file out of the collections directory before starting it again. The way back is a restore on the old server, because root shouldn’t write into a directory that the service can replace by a link.
- [A forged backup reaches a defect of SQLite before or despite the comparison of its schema] → SQLite still has to parse this schema and the file format. The command runs offline on a copy, so a crash leaves the stored collections unchanged, but a worse defect could act with the rights of the operator. Accepted, since only the operator chooses the file.
- [Another program replaces a collection, deletes the lock file, or swaps the collections directory while the application runs] → The lock doesn’t cover this. Operator guidance names the commands to use instead, and says to stop the application before anything else touches the directory.
- [Deleting a collection does not erase backups] → Explain file removal and backup retention separately from logical deletion.
- [The clock is ahead by more than the chosen number of days in a run soon after a deletion] → This run deletes the last two backups of the deleted collection. Accepted, because it needs two rare events, and backups would otherwise stay forever.
- [The clock is behind while the last backup of a collection is made, and the owner then deletes the collection] → This backup looks like the oldest one and goes first. Accepted, because each run with this clock reports it.
- [A run whose clock is ahead deletes the incomplete file that another one writes] → The other run fails.
- [Backups contain article URLs and text that may themselves be sensitive] → Hash-only grant records do not disclose reusable bearer secrets, but backups still need the same protection as the data directory.
- [Per-collection files need extra open, migration, and backup coordination] → Accepted for limiting each connection to one collection and allowing independent export; it is not operating-system isolation.
- [A shared process and disk remain a cross-collection availability dependency] → Maintenance touches only the requested collection and leaves the others unchanged.
