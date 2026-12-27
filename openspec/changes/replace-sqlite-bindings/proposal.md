# Proposal

## Why

The last releases of `direct-sqlite` and `sqlite-simple` are from January 2024, and with them the copy of SQLite that Eselsohr contains.
Nobody can expect a fix of the bindings anymore, and a fix of SQLite needs a release of `direct-sqlite` first.

## What Changes

- Replace both libraries by a component of our own, which binds only the functions of SQLite that Eselsohr uses.
- **BREAKING**: link the SQLite of the system, so building needs its header, and the executable its shared library.
- Remove the modules for virtual tables, such as those of full-text search, from each connection, because a system builds SQLite with more parts than Eselsohr uses.
- Stop at the start if the SQLite of the system is too old.
- Stop comparing SQLite with the advisories of Debian, since the system updates it.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `collection-storage`: where SQLite comes from, and which parts of it a connection offers.
- `development-workflow`: the comparison with advisories no longer covers SQLite.
- `module-authority`: one component may contain foreign imports.
- `nix-packaging`: SQLite comes from nixpkgs, like the other C libraries.

## Non-goals

- Another schema, other SQL, or another behavior of an operation or a command.
- Bindings for other programs, or for functions that Eselsohr doesn’t call.

## Dependencies and approval gates

It depends on no other change.
The decision [sqlite-library](../../decisions/sqlite-library.md) is open, and this change relies on its assumption.
It would replace the approved decision in `openspec/config.yaml` to use the SQLite that `direct-sqlite` contains.

## Impact

- A new directory `sqlite/`, and `persistence/`, `app/`, the tests, and their packages in `eselsohr.cabal`, `cabal.project`, and the freeze file.
- `nix/`, the workflow `nix`, `hie.yaml`, `scripts/check-advisories.sh`, `scripts/osv-scanner.toml`, `scripts/module-rules.yaml`, and `scripts/cloud-setup.sh`.
- `openspec/config.yaml`, the README, and the guides in `docs/`, above all those for installing and operating.
