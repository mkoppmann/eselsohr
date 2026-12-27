# Tasks

One pull request each, in this order.

- [x] 1.1 Add the component `sqlite`.
  - Goal: typed bindings that can replace both libraries, with tests of their own.
  - Scope: `sqlite/`, the tests of the bindings, `eselsohr.cabal`, `hie.yaml`, `scripts/module-rules.yaml`, `scripts/cloud-setup.sh`, the sources in `nix/`, and the paths that start the workflow `nix`.
  - Checks: values of each type, also empty ones and those with a zero byte or invalid UTF-8; each kind of error; an exception between two statements; no access to a virtual table; a closed connection; the workflow for macOS.
  - Security: no function returns a pointer, and no statement outlives its connection. The second review looks for uses of freed memory, wrong lengths, and wrong types in the calls to C.
- [ ] 1.2 Use it instead of `direct-sqlite` and `sqlite-simple`.
  - Goal: neither library remains, and Eselsohr uses the SQLite of the system.
  - Scope: `persistence/`, `app/`, the tests, the pins, `nix/`, the script for advisories, `openspec/config.yaml`, the README, and `docs/`.
  - Checks: the existing tests, of which only those about the version and the build options of SQLite expect something else; the versions of SQLite on Ubuntu, macOS, and nixpkgs; the release archive on Ubuntu and Debian; a too old SQLite; a file with a virtual table.
- [ ] 1.3 Compare the result with the specs, and archive the change.
