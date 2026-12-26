## MODIFIED Requirements

### Requirement: One Cabal package
The repository SHALL contain a single Cabal package, `eselsohr`, which builds and passes its tests with GHC 9.12.5 and Cabal 3.16.1.0.

#### Scenario: Build and test the package
- **WHEN** a contributor runs `cabal build all` and `cabal test all --test-show-details=direct` in the root of the repository
- **THEN** both commands succeed

### Requirement: Version command
The `eselsohr` executable SHALL print its version for `--version`, and reject missing or unsupported arguments with exit status 1 and usage on stderr.

#### Scenario: Print the version
- **WHEN** a contributor runs `cabal run eselsohr -- --version`
- **THEN** the executable prints `eselsohr` and the version in the manifest, and exits successfully

### Requirement: Pinned dependency resolution
The Hackage index state in `cabal.project` and every dependency version in `cabal.project.freeze` SHALL be pinned and only change deliberately, while machine-local overrides stay untracked.
Pinning makes builds repeatable, but it establishes no trust in the dependencies.

#### Scenario: Offline build
- **WHEN** the build and the tests run with `--offline` after the dependency caches are populated
- **THEN** they succeed with the same versions

### Requirement: Formatting and linting
Every Haskell source SHALL pass Fourmolu 0.20.1.0 with the root `fourmolu.yaml` and HLint 3.10 with its default hints, without broad suppressions.
Outside of the tests, HLint also checks with `scripts/module-rules.yaml` which modules may use certain modules and functions, as the [module-authority spec](../../../../../specs/module-authority/spec.md) requires.
A comment or pragma in a module MUST NOT turn these restrictions off.

#### Scenario: A restricted import
- **WHEN** a library module or the executable uses a restricted module or function outside of the modules named for it
- **THEN** `scripts/check.sh quality` fails

### Requirement: Editor integration
The root `hie.yaml` SHALL let HLS 2.15.0.0 typecheck every Haskell source.
Its behavior inside an editor is not verified.

#### Scenario: Typecheck every source
- **WHEN** a contributor runs `rg --files -g '*.hs' -0 | xargs -0 haskell-language-server-wrapper -j 2`
- **THEN** HLS reports every file worked and zero failures

### Requirement: Native macOS continuous verification
Every night, a workflow SHALL build and test Eselsohr 2 and run its version command on an Apple Silicon runner with one version of macOS, with native GHCup tools and without Nix, and fail if one of these steps fails.
It MUST also run when a push to the default branch changes the pins, the tool versions, or the workflow, because other branches only find their own caches and those of this one.

#### Scenario: Dependency pins change on the default branch
- **WHEN** a push to the default branch changes `cabal.project`, its freeze file, or `scripts/versions.env`
- **THEN** the macOS workflow runs for it, and later runs on other branches restore the caches it saved
