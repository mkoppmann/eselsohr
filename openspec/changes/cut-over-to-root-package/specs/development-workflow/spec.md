## MODIFIED Requirements

### Requirement: One Cabal package
The repository SHALL contain a single Cabal package, `eselsohr`, which builds and passes its tests in the root with GHC 9.12.5 and Cabal 3.16.1.0.

#### Scenario: Build and test the package
- **WHEN** a contributor runs `cabal build all` and `cabal test all --test-show-details=direct` in the root of the repository
- **THEN** both commands succeed

#### Scenario: Run the package
- **WHEN** a contributor runs `cabal run eselsohr -- --version` in the root of the repository
- **THEN** the executable prints its name and version, and exits successfully
