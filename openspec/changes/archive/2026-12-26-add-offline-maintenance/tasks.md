# Tasks

One pull request each, in the order of the numbers.
Each new module changes the manifest, so run `scripts/update-nix.sh` and `nix flake check` too.
1.1 should be merged before Eselsohr 2 is deployed anywhere, since later versions rely on its lock.
A migration has no task, because it waits for the second schema version.

## 1. Exclusion and backup

- [x] 1.1 Lock the collections directory.
  - Goal: a command that replaces or removes files can rely on being alone; this comes first, because every later version has to notice an application of this one.
  - Scope: a module that locks the file `lock` in a resolved collections directory, shared or alone, until the process ends; the value that proves the exclusive lock; the shared lock around `serve`, before it listens, and around `create-collection`; the refusal of a user who doesn’t own the directory; the messages of a refused and of an impossible lock, which names the file.
  - Non-goals: a command that needs the exclusive lock, waiting for the lock, a lock for each collection, and refusing a second server.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Lock.hs` (new), `v2/persistence/Eselsohr/Store/SQLite/Open.hs`, which knows the path of the directory, `v2/app/Main.hs`, `v2/test-sqlite/`; `v2/test-web/ExecutableTests.hs` and `nix/test-module.nix`, which list the files of the directory and now find the lock there.
  - Dependencies: none.
  - Completion checks: `scripts/check.sh` with tests that a started server and a held exclusive lock exclude each other in both orders, with a failing status, before it listens and with unchanged files; that two shared locks go together; that a killed holder leaves nothing to repair, tried with SIGKILL; that two data directories with a link to the same collections exclude each other; that a link, a directory, and an unreadable file in the place of the lock stop a command with a message; that root is refused in a directory of another user without creating a file, tried by hand; and that the lock file has mode 0600 and stays; `scripts/pull-request.sh macos`, because `base` uses another system call there.
  - Security constraints: the lock file is opened without following a link and never truncated or removed.
  - Execution: no change to the manifests except for the new module, and none to the schema; the handle has to stay reachable as long as the lock is needed, because GHC closes a forgotten one.
  - Verified on x86-64 Linux and Apple Silicon macOS: `scripts/check.sh build` and `nix flake check` passed, and on Linux also the other checks.
    The new tests failed for versions that follow a link, wait for a named pipe, truncate the file, give it another mode, ignore the owner or a refused lock, request only a shared one, or lose the lock after a garbage collection.
    By hand on Linux, root was refused in a directory of another user and created no file, and the server kept the lock after SIGINT while requests were still writing.
    The test of an unreadable file does nothing for root, who can read every file.
- [x] 1.2 Check a copy of a collection.
  - Goal: a backup and a restore accept exactly the same files; this comes before both, and can be reviewed without them.
  - Scope: a function that checks an opened copy in the order of `design.md` and returns its identity, or the reason for the refusal without stored values; the schema to compare with, from a new collection in memory; a backup of version 1 as a file in the tests, which is easy to replace, and the rule in the Haddock of `Eselsohr.Store.SQLite.Schema` when a changed schema needs a new version.
  - Non-goals: commands, copying, a comparison with several versions, and decoding every row, which each operation does itself.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Check.hs` (new), `v2/persistence/Eselsohr/Store/SQLite/Schema.hs`, `v2/test-sqlite/`.
  - Dependencies: 1.1, which changes the same manifest.
  - Completion checks: `scripts/check.sh` with SQLite tests that accept new and filled collections and the stored backup, and that refuse, each with the expected reason, files without their last 1 to 12 bytes, whose last page belongs to `article`, files cut off at each page, two backups in one file, a header for a write-ahead log, a version 2 with an additional table, a view in the place of `article`, an additional view, trigger, table, and index, a missing index, a virtual table, another SQL text for the same table, another text encoding, version 0, a missing, second, and malformed identity, a damaged page, a violated foreign key, a repeated row of the schema, an entry in the wrong place of each index with repeated keys, no grant, and grants without a root; and a test that a refused schema stops the check before any table is read.
  - Security constraints: nothing reads a table or runs the integrity check before the comparison of the schema has succeeded.
  - Execution: a second reviewer tries to get a file accepted that runs code of its own or shows other data than its tables contain.
  - Verified on x86-64 Linux and Apple Silicon macOS: `scripts/check.sh build` passed, and on Linux also the other checks.
    At least one test failed for each of 20 deliberate mistakes in the check, such as a missing or a later step.
    The second reviewer got a file accepted whose index hid a link from its owner; the order of the indexes is checked since then.
    About 44,000 random changes of a file found nothing else.
- [x] 1.3 Add the command for backups.
  - Goal: an operator can back up a collection without stopping the application, and knows from the status whether it worked.
  - Scope: the copy through the backup API into a file without a name, whose descriptor stays open; the command `backup COLLECTION` with binary output, the check before the first byte, the refusal of a terminal, and its messages; the longer wait for a blocked collection, for which `withExistingCollection` and `whileBlocked` take the time, while requests keep theirs.
  - Non-goals: a restore, several collections at once, a destination other than standard output, compression, and encryption.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Backup.hs` (new), `v2/persistence/Eselsohr/Store/SQLite/Open.hs`, `v2/app/Main.hs`, `v2/test-sqlite/`, `v2/test-web/ExecutableTests.hs`.
  - Dependencies: 1.1 and 1.2.
  - Completion checks: `scripts/check.sh` with tests that a backup passes the check of 1.2 and contains the articles, grant hashes, and names of links; that one made while a server adds articles contains all that were stored before; that a server shows, adds, and deletes articles while nobody reads the output; that a damaged, a deleted, and a missing collection, one of a newer version, one that stores another identity, one with a write-ahead log, one that stays blocked, and a malformed identifier give a failing status and a message without output, and a terminal, a full disk, also for the last buffer, and a closed pipe a failing status; that two backups run at once, also beside the leftover of a killed one; that a killed backup leaves no contents behind; that the bytes of the collection and its neighbor are unchanged; that a collection with a journal of an interrupted write is recovered first; and that neither the output nor a message contains a bearer. `scripts/pull-request.sh macos`, because the copy has no name while SQLite writes to it.
  - Security constraints: the copy is created exclusively with mode 0600 and loses its name before the first page is written; the stored collection is closed before the check begins.
  - Execution: no change to the schema; measure how long the stored collection stays locked for 5,000 articles with long URLs, and page loads and additions during repeated backups, against a run without them.
  - Verified on x86-64 Linux and Apple Silicon macOS: `scripts/check.sh build` passed, and on Linux also the other checks. By hand on Linux: an output of every size below the one that the backup needs, a full collections directory, a collection that stays blocked, leftovers with the names that the command chooses first, and additions without a pause on a slowed disk. Mutations of the steps were caught, except leaving out the last check, which no known file fails. The second reviewer ended about 2,000 backups at random moments and damaged about 7,900 collections.
- [x] 1.4 Let operators run backups on NixOS and in a container.
  - Goal: a backup of a deployed Eselsohr takes one documented command, before the first collection there matters to someone.
  - Scope: the command `eselsohr-backup` of the NixOS module, which runs like `eselsohr-create-collection`; a backup in `nix/test-module.nix` and `nix/test-image.sh`; the guidance in the README for the plain executable, NixOS, and the container: a loop over all collections, which finds them as root in the volume of the container, because the image has no shell, a new file that replaces the previous backup only after a success, the permissions that the shell chooses, what a backup contains, how long to keep it, and why nobody should copy the file of a collection in use.
  - Non-goals: a timer, a place for backups, and other maintenance commands.
  - Likely files: `nix/module.nix`, `nix/test-module.nix`, `nix/test-image.sh`, `README.md`.
  - Dependencies: 1.3.
  - Completion checks: `nix flake check` and `nix/test-image.sh`, where the output is an SQLite database with the added article; the loop of the README tried with two collections, of which one is damaged and keeps its previous backup.
  - Security constraints: the backup reaches neither the journal nor the Nix store, and other users of the machine can’t run the command or read its output.
  - Verified on x86-64 Linux: `nix flake check` and `nix/test-image.sh` passed.
    The test of the module takes the script from the README and runs it with two collections, of which one is damaged.
    A backup that systemd stops early was first reported as a success, which a reviewer noticed; the new test failed before the correction.
    By hand, the previous backups also survived a full disk and a stopped container.
- [x] 1.5 Store backups of all collections and delete old ones.
  - Goal: an operator schedules one command and needs no script.
  - Scope: `backup-all [--days DAYS] DIRECTORY`, pure functions for the names and the choice of old backups, and the README for the plain executable.
  - Completion checks: a test for each scenario of the four requirements about `backup-all`; by hand, the command killed at each of its system calls; `scripts/pull-request.sh macos`.
  - Security constraints: the new files have mode 0600, and only names that the command gives are deleted.
  - Verified on x86-64 Linux and Apple Silicon macOS: `scripts/check.sh build` passed, and on Linux also the other checks and the one by hand.
- [x] 1.6 Run them daily on NixOS, and with the container.
  - Goal: the operator of a deployed Eselsohr copies no script.
  - Scope: the options `services.eselsohr.backup.enable` and `days`, a unit with a timer and a limit for its duration, a directory that the service can’t open, a second container, and the README, where this replaces the script.
  - Dependencies: 1.5.
  - Completion checks: `nix flake check` and `nix/test-image.sh`.
  - Verified on x86-64 Linux: both, and by hand that the service can’t reach the backups through the process that writes them.

## 2. Restore

- [x] 2.1 Add the command for a restore.
  - Goal: a backup becomes a collection again, on the same server or on another one, and neither a bad backup nor an interruption costs the stored collection.
  - Scope: a module with the steps of `design.md`, which takes the exclusive lock, an optional collection to replace, and the input; the recovery of a stored file under an exclusive lock of SQLite, which the cleanup of slice 5 needs too; the command `restore [--replace COLLECTION]`, which holds the lock alone, reads standard input, refuses a terminal and a closed input, and names the restored collection; its messages, and one for commands that can’t get the lock alone; the README for the plain executable, which says so far that no command restores a backup.
  - Non-goals: NixOS, the container, and the guidance about a move, which are 2.2; an import of articles, a restore of several collections at once, and a way to look into a backup first.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Restore.hs` (new), `v2/persistence/Eselsohr/Store/SQLite/Open.hs`, `v2/app/Main.hs`, `v2/test-sqlite/`, `v2/test-web/ExecutableTests.hs`, `README.md`.
  - Dependencies: 1.1, 1.2, and 1.3.
  - Completion checks: `scripts/check.sh` with tests that stop after each step over an empty directory, an intact collection, one with a journal that SQLite needs and one with a journal that it ignores, a damaged one with and without either journal, a write-ahead log, and a journal without its file, and then find the previous or the restored contents and restore again; that refuse to replace a stored collection unless asked to replace this one, one that another connection reads or writes, and every kind of file that 1.2 refuses, each with unchanged files; that a server prevents the restore; that a neighboring collection is unchanged; that a backup from before a revocation restores the revoked link; that a restored collection opens in another data directory with its owner URL; and that a killed restore leaves nothing that stops the next one. `scripts/pull-request.sh macos`, because SQLite, the directory, and the closed input behave differently there.
  - Security constraints: nothing reads a table of the backup before its schema was compared; the stored collection is opened only after the backup was accepted; the copy is created exclusively with mode 0600; the functions that replace files take the exclusive lock.
  - Execution: no change to the schema; end the finished command at each of its system calls, and let each of those that touch files fail once; a second reviewer tries to damage a stored collection with a forged or interrupted restore.
  - Verified on x86-64 Linux and Apple Silicon macOS: `scripts/check.sh build` passed, and on Linux also the other checks.
    At least one test failed for each of 22 deliberate mistakes in the command and the check, such as a missing step.
    By hand on Linux, the command was ended at each of its system calls, and each of those that read, write, or change files failed once, over four states of a collection; it was the previous or the restored one every time.
    The second reviewer ended about 1,100 restores with signals, tried about 2,000 with full disks, foreign permissions, other journal modes, or programs that died while writing, and forged about 300 backups.
    One of these contained a chain of links so long that the owner couldn’t delete the collection, which the check of a copy refuses since then.
- [x] 2.2 Let operators restore on NixOS and in a container.
  - Goal: an operator who lost a collection, or moves to another server, finds the commands and their consequences in one place.
  - Scope: the command `eselsohr-restore` of the NixOS module, which runs like `eselsohr-backup` with the file as its standard input; a restore in `nix/test-module.nix` and in `nix/test-image.sh`, where a second container with the same volume runs it while the first one is stopped; the guidance in the README: stop the application and everything else that uses the directory, restore, and start it again; a restore brings back deleted articles and revoked links; deleting a collection doesn’t erase its backups; a move stops the old application before the backup, and takes the old file with its journal out of the collections directory before starting it again, because the old server otherwise accepts every link, also after its revocation on the new one.
  - Non-goals: a command that stops and starts the service by itself, a restore of all collections, and the cleanup of deleted collections.
  - Likely files: `nix/module.nix`, `nix/test-module.nix`, `nix/test-image.sh`, `README.md`.
  - Dependencies: 2.1.
  - Completion checks: `nix flake check` and `nix/test-image.sh`, with a refused restore beside the running service, one after it was stopped, and a page with the articles of the backup afterward; the guidance followed by hand for a replacement and for a move between two data directories.
  - Security constraints: only root can run the command on NixOS, neither the articles nor a bearer reach the journal or the log of the container, and the restored file belongs to the user of the service.
  - Verified on x86-64 Linux: `nix flake check` and `nix/test-image.sh` passed.
    The test of the module runs the commands of the README for a replacement on NixOS.
    By hand, those for the container were taken from the README too, and after a move between two containers, the old one accepted a link that was revoked on the new one until its file was gone.
    On NixOS, a pipe, a terminal, a closed input, and an incomplete backup were tried by hand, and a restore continued after `systemd-run` had been ended.
    A reviewer who followed an earlier text with small slips lost changes without a message and revived the collection on the old server, so the text now keeps a backup of the present collection and names the way back after a move.

## 3. Article-only export

- [x] 3.1 Add the command for an export.
  - Goal: someone who moves to another program can take the articles along, without anything about the links of the collection.
  - Scope: a pure module that writes articles as a file with bookmarks; a module that reads all articles from a checked copy, for which the module for backups passes on this copy before it is rebuilt; the command `export COLLECTION` with its messages; the README for the plain executable.
  - Non-goals: an import, another format, a choice of articles, an export for the holder of a link, and NixOS and the container, which are 3.2.
  - Likely files: `v2/src/Eselsohr/BookmarkFile.hs` (new), `v2/persistence/Eselsohr/Store/SQLite/Export.hs` (new), `v2/persistence/Eselsohr/Store/SQLite/Backup.hs`, `v2/app/Main.hs`, `v2/test/`, `v2/test-sqlite/`, `v2/test-web/ExecutableTests.hs`, `README.md`.
  - Dependencies: 1.3 and the tags of `add-tags-and-search`.
  - Completion checks: `scripts/check.sh` with tests that compare a whole file; that read generated files again, whose titles, tags, and URLs look like markup; that an export contains every article, the newest first, and leaves the files of the collection as they were; that nothing locks the collection afterward; that a blocked, a missing, and a deleted collection, and one with a malformed article among valid ones give a failing status and a message without output; and that an export beside a running server is exactly the expected file. An export with such texts, imported into Firefox, Chromium, and two bookmark managers by hand.
  - Security constraints: all texts are escaped; neither the output nor a message contains a grant, a bearer, or an identifier.
  - Execution: no change to the schema and no dependency; measure how long the collection stays locked against a query in the stored collection.
  - Verified on x86-64 Linux and Apple Silicon macOS: `scripts/check.sh build` passed, and on Linux also the other checks.
    At least one test failed for each of 18 deliberate mistakes, such as a text that isn’t escaped; for an order that ignores identifiers, the test had to be corrected first.
    By hand on Linux, the four programs in `design.md` imported an export with such texts.
    The second reviewer exported every character that a title or a tag may contain, and ran 284 exports beside writers or while the file was replaced or damaged, of which every successful one was complete.
- [x] 3.2 Let operators export on NixOS and in a container.
  - Goal: an export of a deployed Eselsohr takes one documented command.
  - Scope: the command `eselsohr-export` of the NixOS module, which runs like `eselsohr-backup`; an export in `nix/test-module.nix` and `nix/test-image.sh`; the README for both, beside the plain executable.
  - Non-goals: an export of all collections at once, and other formats.
  - Likely files: `nix/module.nix`, `nix/test-module.nix`, `nix/test-image.sh`, `README.md`.
  - Dependencies: 3.1.
  - Completion checks: `nix flake check` and `nix/test-image.sh`, where the output contains the title of the added article, and neither the journal nor the log of the container does; and the commands of the README, tried by hand.
  - Security constraints: other users of the machine can’t run the command.
  - Verified on x86-64 Linux: `nix flake check` and `nix/test-image.sh` passed.

## 4. Root reset

- [x] 4.1 Add the command that resets the owner.
  - Goal: an owner whose link is lost or stolen gets a new one, and no earlier link works afterward.
  - Scope: `reset-owner COLLECTION`, the identifier in the message of `create-collection`, and the README for the plain executable.
  - Completion checks: a test for each scenario of “Root reset”, and, by hand, the command killed at each of its system calls.
  - Security constraints: the secret appears only on standard output.
  - Verified on x86-64 Linux and Apple Silicon macOS: `scripts/check.sh build` passed, and on Linux also the check by hand.
- [x] 4.2 Let operators reset the owner on NixOS and in a container.
  - Goal: an operator of a deployed Eselsohr can replace an owner link.
  - Scope: `eselsohr-reset-owner` in the NixOS module, `docker exec` for the container, a test of both, and the README.
  - Dependencies: 3.2 and 4.1.
  - Completion checks: `nix flake check` and `nix/test-image.sh`.
  - Security constraints: only root can run the command, and neither the journal nor the log of the container contains the URL.
  - Verified on x86-64 Linux: `nix flake check` and `nix/test-image.sh` passed.

## 5. Deleted-file cleanup

- [x] 5.1 Add the command that removes the files of deleted collections.
  - Goal: a deleted collection leaves nothing behind, and the daily backups continue to succeed.
  - Scope: `cleanup [--backups DIRECTORY]`, and the README for the plain executable.
  - Completion checks: a test for each scenario of the two requirements, and, by hand, the command killed at each of its system calls; `scripts/pull-request.sh macos`.
  - Security constraints: the function takes the exclusive lock, and no file is removed before its recovery and all checks.
  - Verified on x86-64 Linux, and the tests also on macOS.
- [x] 5.2 Let operators clean up on NixOS and with the container.
  - Goal: the operator of a deployed Eselsohr removes these files with documented commands.
  - Scope: `eselsohr-cleanup` in the NixOS module, which can only read the stored backups, a second container, a test of both, and the README.
  - Dependencies: 5.1.
  - Completion checks: `nix flake check` and `nix/test-image.sh`.

## 6. Exit review

- [x] 6.1 Review failure recovery, other schema versions, unchanged neighboring collections, and restored revocation semantics; verified by Build, Test, Quality, HLS, Specs, and Diff checks.
  - Verified on x86-64 Linux, also by about 36,000 random steps of all commands beside a server, each compared with a model, and by killing `backup-all`, `restore`, `reset-owner`, and `cleanup` at each of their system calls.
  - Found and fixed: messages and guidance that led operators to delete the last backup or to replace a damaged file without a copy, and a warning about the clock after a deletion during `backup-all`.
