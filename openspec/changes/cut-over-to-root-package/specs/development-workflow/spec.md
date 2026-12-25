## ADDED Requirements

### Requirement: Version 1 stays available
The repository SHALL keep a tag on the last commit of version 1, and the README SHALL link to it for readers who want to see the version before LLMs touched the code base.

#### Scenario: Look at version 1
- **WHEN** a reader follows the link in the README
- **THEN** it shows the commit that the rewrite started from, with the legacy `Lib` tree that the default branch no longer contains

## MODIFIED Requirements

### Requirement: Independent replacement package
The replacement SHALL build, test, and run as the only package of the root Cabal project.
No legacy code remains on the default branch: it MUST NOT contain the legacy `Lib` tree, and the solved plan MUST NOT contain legacy components or dependencies used only by them.
Build and Test pass from the repository root with GHC 9.12.5 and Cabal 3.16.1.0.
The root `cabal build` and `cabal test` are the passing baseline.

#### Scenario: Build and test the replacement
- **WHEN** a contributor runs `cabal build all` and `cabal test all --test-show-details=direct` from the repository root
- **THEN** both commands succeed with GHC 9.12.5 and Cabal 3.16.1.0

#### Scenario: Run the replacement from the root
- **WHEN** a contributor runs `cabal run eselsohr -- --version` from the repository root, using the accepted executable name
- **THEN** the replacement executable prints its version and exits successfully

#### Scenario: Solved plan excludes the legacy package
- **WHEN** the root project's package plan is inspected
- **THEN** it contains the replacement components and their pinned dependencies, and no legacy component or legacy-only dependency
