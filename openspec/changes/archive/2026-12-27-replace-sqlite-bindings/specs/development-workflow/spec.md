## MODIFIED Requirements

### Requirement: Comparison with security advisories
Every night, a workflow SHALL compare the versions of the freeze file, GHC, and Cabal with the advisories of the Haskell Security Response Team.
It MUST fail if one of them is affected, unless `scripts/osv-scanner.toml` names this single advisory and says why it does not matter here.
It also runs for a pull request that changes these versions.

#### Scenario: A pinned version is affected
- **WHEN** an advisory applies to a pinned version and `scripts/osv-scanner.toml` does not name it
- **THEN** the run fails and shows the advisory, the package, and the fixed version if there is one

### Requirement: Limits of the advisories
The comparison MUST fail if it does not read every version of the freeze file, or does not report the known advisories for old versions of Warp, GHC, and Cabal, since a scan that reads nothing also finds nothing.
It misses defects in C code, unless an advisory names the package that contains it, those in libraries of the system, such as SQLite, and single advisories that are missing in the download.

#### Scenario: Nothing to compare
- **WHEN** the check can’t read the freeze file or load the advisories
- **THEN** the run fails instead of reporting that it found nothing

## REMOVED Requirements

### Requirement: Reviewed advisories of SQLite
**Reason**: Eselsohr contains no SQLite anymore, and the system updates its own.
**Migration**: None.
