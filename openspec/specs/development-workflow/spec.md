# development-workflow Specification

## Purpose
How contributors build, test, and check Eselsohr 2 natively on Linux and macOS, without Nix or a particular container setup.

## Requirements

### Requirement: Independent replacement package
The replacement SHALL build and test as the `eselsohr-v2` package of `cabal-v2.project` with GHC 9.12.5 and Cabal 3.16.1.0, and MUST NOT use code of the legacy package.
The legacy `cabal build` and `cabal test` in the repository root fail and say nothing about the replacement.

#### Scenario: Build and test the replacement
- **WHEN** a contributor runs `cabal build --project-file=cabal-v2.project all` and `cabal test --project-file=cabal-v2.project all --test-show-details=direct` from the repository root
- **THEN** both commands succeed

#### Scenario: Solved plan excludes the legacy package
- **WHEN** the package plan of the project is inspected
- **THEN** it does not contain the legacy `eselsohr` package

### Requirement: Version command
The `eselsohr-v2` executable SHALL print its version for `--version`, and reject missing or unsupported arguments with exit status 1 and usage on stderr.

#### Scenario: Print the version
- **WHEN** a contributor runs `cabal run --project-file=cabal-v2.project eselsohr-v2 -- --version`
- **THEN** the executable prints `eselsohr-v2 0.1.0.0` and exits successfully

#### Scenario: Reject an unsupported argument
- **WHEN** the executable runs without arguments or with an unsupported one
- **THEN** it prints its usage on stderr and exits with status 1

### Requirement: Pinned dependency resolution
The Hackage index state in `cabal-v2.project` and every dependency version in `cabal-v2.project.freeze` SHALL be pinned and only change deliberately, while machine-local overrides stay untracked.
Pinning makes builds repeatable, but it establishes no trust in the dependencies.

#### Scenario: Repeated resolution is stable
- **WHEN** a contributor runs `cabal freeze --project-file=cabal-v2.project` without changing bounds or the index state
- **THEN** the freeze file stays the same

#### Scenario: Offline build
- **WHEN** the build and the tests run with `--offline` after the dependency caches are populated
- **THEN** they succeed with the same versions

### Requirement: Formatting and linting
Every Haskell source in `v2/` SHALL pass Fourmolu 0.20.1.0 with the root `fourmolu.yaml` and HLint 3.10 with its default hints, without broad suppressions.

#### Scenario: A violation fails the check
- **WHEN** a v2 source contains a formatting or lint violation
- **THEN** `scripts/check.sh quality` fails

### Requirement: Editor integration
The root `hie.yaml` SHALL let HLS 2.15.0.0 typecheck every v2 source and no source outside `v2/`.
As a language server, HLS starts and stops cleanly, but its behavior inside an editor is not verified.

#### Scenario: Typecheck every replacement source
- **WHEN** a contributor runs `rg --files v2 -g '*.hs' -0 | xargs -0 haskell-language-server-wrapper -j 2`
- **THEN** HLS reports every v2 file worked and zero failures

### Requirement: Native macOS verification
The build, the tests, the version command, the offline build, formatting, linting, and HLS SHALL pass on Apple Silicon macOS from empty Cabal caches, with the Xcode Command Line Tools, GHCup, and no Nix.
No platform besides this one and x86-64 Linux is verified.

#### Scenario: Fresh macOS checkout
- **WHEN** a contributor on Apple Silicon macOS installs the native tools, runs `cabal update`, and runs the checks
- **THEN** every command succeeds and the solved plan matches the freeze file

### Requirement: Specifications and changes in OpenSpec
Implemented and verified behavior SHALL be specified in `openspec/specs/`, and planned or unfinished work by one change per milestone in `openspec/changes/`.
All of them pass `openspec validate --all --strict`.

#### Scenario: Complete a milestone
- **WHEN** a change’s tasks and exit review are complete
- **THEN** it is archived, and its delta specs become part of the main specs
