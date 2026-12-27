# Design

## Context

Eselsohr opens a file, runs statements with parameters, reads their rows, and asks whether a transaction is active.
For this, it uses about 25 functions of SQLite, while `direct-sqlite` and `sqlite-simple` together have 7,500 lines.

Other packages don’t help: `persistent-sqlite` contains an even older SQLite, `sq` and `selda-sqlite` build on `direct-sqlite`, and `beam-sqlite` on `sqlite-simple`.

## Goals / Non-Goals

**Goals:**

- Security fixes of SQLite need no release of a Haskell library, and reach an installed executable without one of Eselsohr.
- Waiting, locks, rollbacks, and errors stay as they are, which the existing tests show.

**Non-Goals:**

- A general library for SQLite.

## Decisions

### Bindings of our own

The component `sqlite` binds the C functions and offers a small typed interface, and `persistence` uses nothing else to talk to SQLite.

- `direct-sqlite` can also link the SQLite of the system, but its bindings would stay without a maintainer.
- `dani-sqlite` is a fork of both libraries that also links the SQLite of the system, but it has one maintainer and two releases, so it could soon need a replacement too.
- `bindings-sqlite3` contains only the raw functions, so the typed interface, which is the larger part, would still be ours.

A foreign import can do anything, and GHC rejects it in the other libraries and the executable.
A component of its own keeps this rule for them.

### SQLite of the system

Ubuntu, Debian, macOS, and nixpkgs contain SQLite and update it when it has a weakness.
On NixOS and in the container image, SQLite comes from the nixpkgs that `flake.lock` pins, so a fix arrives with `nix flake update`, like those of glibc.

- A copy in the repository would be the same everywhere, but would add 9 MB of C, and an update of Eselsohr for each fix.
- A package that contains only SQLite doesn’t exist on Hackage.

Each system chooses the version and the options of its SQLite.
So Eselsohr sets and checks every setting that it relies on, as before, and the tests run with the versions of Ubuntu, macOS, and nixpkgs.
The one of macOS starts in its defensive mode, which forbids the backup to work without a journal, and keeps the files of a write-ahead log, so the bindings turn both off everywhere.
SQLite 3.44 is the oldest one that knows all statements, and the tests run on Ubuntu 24.04 with 3.45 and on macOS 26.

### No virtual tables

Many weaknesses of SQLite are in full-text search and other extensions, which systems include, and a file can define a virtual table that uses them.
So Eselsohr looks at the schema of a collection first, and doesn’t open it if there is such a table.

Besides, each statement is prepared with `SQLITE_PREPARE_NO_VTAB`, and SQLite then refuses it if it uses a virtual table, also through a view or a trigger.
This isn’t enough alone, because SQLite 3.45 lets a constraint call functions that read these tables on their own.

- SQLite can also remove the modules of these tables from a connection, but functions of full-text search remain and then use freed memory.
- Each opening could compare the whole schema, as a restore does, but the file belongs to Eselsohr, and an additional index does no harm.

### No comparison with advisories

The comparison knows only the version of a copy, not the patches of a system.

## Risks / Trade-offs

- [A mistake in a binding corrupts memory] → The C compiler compares each import with the header, although it converts numbers of another size without a word. The pointers of SQLite never leave the component, and a second review tries to break it.
- [The SQLite of a system behaves differently] → The suite runs with three versions, and the workflow for macOS before each merge that changes the bindings.
- [Nothing reports a weakness of the SQLite that `flake.lock` pins] → Each health pass updates it, as for the other C libraries of nixpkgs.
- [The release archive needs a library that a minimal system may lack] → The guide names its package.
