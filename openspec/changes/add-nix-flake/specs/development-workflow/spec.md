## MODIFIED Requirements

### Requirement: Cache keys reflect build inputs
The replacement workflows SHALL use the committed pins instead of updating them.
Except for releases, those with Cabal SHALL key their cache of GHC, Cabal, and GHCup’s list of versions by operating system, architecture, and both versions, and that of the dependencies also by the project and freeze file.
The one for Nix SHALL key its cache by the platform, `flake.lock`, and the Nix files for the dependencies.
No key covers the runner’s C compiler and libraries, and no run has met their update yet.

#### Scenario: Dependency pins change
- **WHEN** a commit changes the freeze file or the project file
- **THEN** the run doesn’t reuse the dependencies that were built from the old pins

#### Scenario: Warm run
- **WHEN** a run follows another with unchanged inputs on the same platform
- **THEN** it restores GHC, Cabal, and the dependencies and still builds and tests the current source
