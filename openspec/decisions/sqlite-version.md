# The version of SQLite

Should Eselsohr keep the SQLite that `direct-sqlite` contains?
It is version 3.45.0 from January 2024, and `direct-sqlite` has had no release since.

- Keep: SQLite stays part of the executable and is the same on every system, but gets fixes only when `direct-sqlite` does.
- System: with the flag `systemlib`, the operating system or Nix delivers SQLite and its fixes. Its version and enabled parts then differ between systems, deployment needs the library, and D4 is reversed.
- Copy: the repository contains `direct-sqlite` with a current `sqlite3.c` of about 9 MB, which has to be updated by hand.

Assumption: keep.
Every CVE published for this version until 2026-12-25 needs SQL or a database file from an attacker, a part of SQLite that isn’t built, or a C function that nothing calls.
The SQL of Eselsohr is fixed, it opens only files from its own data directory, and full-text search, which many of these CVEs concern, is turned off.
The restore in `add-offline-maintenance` is the first feature that may open foreign files, so its spec requires a comparison of their schema first.
The nightly comparison with advisories asks for a new review from 2027-04-01 on.

Another choice makes sense if a CVE doesn’t need any of this, or if Eselsohr needs a feature or fix of a newer SQLite.
Changing it later leaves the storage code as it is.
The system library costs a flag, the requirement in the collection-storage spec, and a package in CI, in the cloud setup, and at deployment.
A copy costs a directory, an entry in `cabal-v2.project`, and regular updates.

Relied on by: `cabal-v2.project` and `scripts/osv-scanner.toml`.
