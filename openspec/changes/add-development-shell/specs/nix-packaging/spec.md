## ADDED Requirements

### Requirement: Development shell
`nix develop` SHALL provide GHC, Cabal, HLS, Fourmolu, HLint, and the pinned dependencies, such that `scripts/check.sh quality` and `scripts/check.sh build` succeed without a download from Hackage by Cabal.
Contributing MUST NOT require this shell.

#### Scenario: Build in the shell
- **WHEN** a contributor enters the shell in a fresh checkout and runs `scripts/check.sh build`
- **THEN** Cabal compiles only Eselsohr itself, and the tests pass
