# development-workflow Specification

## Purpose
How contributors build, test, and check Eselsohr 2 natively on Linux and macOS, without Nix or a container, and what CI verifies.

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

### Requirement: Pinned dependency resolution
The Hackage index state in `cabal-v2.project` and every dependency version in `cabal-v2.project.freeze` SHALL be pinned and only change deliberately, while machine-local overrides stay untracked.
Pinning makes builds repeatable, but it establishes no trust in the dependencies.

#### Scenario: Offline build
- **WHEN** the build and the tests run with `--offline` after the dependency caches are populated
- **THEN** they succeed with the same versions

### Requirement: Comparison with security advisories
Every night, a workflow SHALL compare the versions of the freeze file, GHC, and Cabal with the advisories of the Haskell Security Response Team, and the SQLite source in `direct-sqlite` with those of Debian.
It MUST fail if one of them is affected, unless `scripts/osv-scanner.toml` names this single advisory and says why it does not matter here.
It also runs for a pull request that changes these versions.
A run started by the schedule has not been observed yet.

#### Scenario: A pinned version is affected
- **WHEN** an advisory applies to a pinned version and `scripts/osv-scanner.toml` does not name it
- **THEN** the run fails and shows the advisory, the package, and the fixed version if there is one

### Requirement: Reviewed advisories of SQLite
Only for SQLite, which sometimes gets dozens of advisories in a month, `scripts/osv-scanner.toml` SHALL ignore all of them for the reviewed version until a date.
From this date on, the check MUST fail until someone has reviewed the newer ones.

#### Scenario: The review has expired
- **WHEN** the date is reached, or the pinned `direct-sqlite` contains another version of SQLite that has advisories
- **THEN** the run fails and lists the advisories for this version

### Requirement: Limits of the advisories
The comparison MUST fail if it does not read every version of the freeze file, or does not report the known advisories for old versions of Warp, GHC, Cabal, and SQLite, since a scan that reads nothing also finds nothing.
It misses defects in other C code that a package contains, unless an advisory names the package, those of SQLite that Debian fixed with a patch in a version older than the bundled one, and single advisories that are missing in the download.

#### Scenario: Nothing to compare
- **WHEN** the check can’t read the freeze file or load the advisories
- **THEN** the run fails instead of reporting that it found nothing

### Requirement: Formatting and linting
Every Haskell source in `v2/` SHALL pass Fourmolu 0.20.1.0 with the root `fourmolu.yaml` and HLint 3.10 with its default hints, without broad suppressions.
Outside of the tests, HLint also checks with `v2/.hlint.yaml` which modules may use certain modules and functions, as the [module-authority spec](../module-authority/spec.md) requires.
A comment or pragma in a module MUST NOT turn these restrictions off.

#### Scenario: A restricted import
- **WHEN** a library module or the executable uses a restricted module or function outside of the modules named for it
- **THEN** `scripts/check.sh quality` fails

### Requirement: Editor integration
The root `hie.yaml` SHALL let HLS 2.15.0.0 typecheck every v2 source and no source outside `v2/`.
Its behavior inside an editor is not verified.

#### Scenario: Typecheck every replacement source
- **WHEN** a contributor runs `rg --files v2 -g '*.hs' -0 | xargs -0 haskell-language-server-wrapper -j 2`
- **THEN** HLS reports every v2 file worked and zero failures

### Requirement: Native macOS verification
The build, the tests, the version command, the offline build, formatting, linting, and HLS SHALL pass on Apple Silicon macOS with the Xcode Command Line Tools, GHCup, and no Nix.
The workflow for macOS runs only the build, the tests, and the version command.
The other checks last passed there before the move to GHC 9.12.5.
HLS then failed for three test sources, and the fix is only verified on Linux.
No platform besides this one and x86-64 Linux is verified.

#### Scenario: Fresh macOS checkout
- **WHEN** a contributor on Apple Silicon macOS installs the native tools, runs `cabal update`, and runs the checks with empty Cabal caches
- **THEN** every command succeeds and the solved plan matches the freeze file

### Requirement: Specifications and changes in OpenSpec
Implemented and verified behavior SHALL be specified in `openspec/specs/`, and planned or unfinished work by one change per milestone in `openspec/changes/`.
All of them pass `openspec validate --all --strict`.
A requirement in `openspec/specs/` MUST NOT have more than 500 characters before its scenarios, because people read it.

#### Scenario: Complete a milestone
- **WHEN** a change’s tasks and exit review are complete
- **THEN** it is archived, and its delta specs become part of the main specs

#### Scenario: Long requirement
- **WHEN** a requirement in `openspec/specs/` has 501 characters
- **THEN** `scripts/check.sh specs` fails and names it

### Requirement: Native Linux continuous integration
Pull requests and pushes to `rewrite` SHALL build and test the replacement natively on x86-64 Linux with the pinned GHC and Cabal, and in a parallel job check the formatting, the lints, and the specs.
A run MUST NOT succeed if one of these checks fails, or if a test suite selects no tests.
HLS is not part of these runs.

#### Scenario: A suite selects no tests
- **WHEN** a test suite runs with a pattern that matches none of its tests, or without any tests
- **THEN** it reports that no test is selected and fails

### Requirement: Least-privilege workflow permissions
The replacement workflows SHALL use read-only default token permissions.
Pull request jobs MUST NOT receive publication credentials.

#### Scenario: Inspect workflow permissions
- **WHEN** the workflow definitions are inspected
- **THEN** the default token permissions are read-only and no pull request job references a publication secret

### Requirement: Cancellation of superseded runs
A newer push to the same branch or pull request SHALL cancel the run of the replacement workflow for the older commit.

#### Scenario: Push twice in quick succession
- **WHEN** a second commit is pushed to a branch while the run for the first one is in progress
- **THEN** the first run is cancelled and the second run proceeds

### Requirement: Cache keys reflect build inputs
The replacement workflows that build with Cabal SHALL key their cache of GHC, Cabal, and GHCup’s list of versions by the operating system, the architecture, and both versions, and their cache of the dependencies also by `cabal-v2.project` and `cabal-v2.project.freeze`.
They MUST use the committed pins instead of updating or freezing the dependencies.
Neither key covers the C compiler and the system libraries of the runner, which GitHub updates, and no run after such an update has been observed.

#### Scenario: Dependency pins change
- **WHEN** a commit changes the freeze file or the project file
- **THEN** the run doesn’t reuse the dependencies that were built from the old pins

#### Scenario: Warm run
- **WHEN** a run follows another with unchanged inputs on the same platform
- **THEN** it restores GHC, Cabal, and the dependencies and still builds and tests the current source

### Requirement: Scoped legacy jobs
A change SHALL NOT rebuild the legacy application or its image if it only touches paths that are known not to affect them, such as `v2/` and `README.md`.
Every other path, also an unknown one, MUST start the legacy checks and the scan of the image, and the required check `gate` MUST NOT stay pending forever or pass without them.
Not observed yet are legacy checks that pass on a push to `rewrite`, a pull request from a fork, and one whose base changed.

#### Scenario: Replacement-only change
- **WHEN** a change touches only files in `v2/`
- **THEN** the replacement workflow runs, and the legacy application and its image are not rebuilt

#### Scenario: Shared configuration change
- **WHEN** a change touches configuration shared by both packages, such as `fourmolu.yaml`
- **THEN** the checks of every package that uses it run

#### Scenario: A needed legacy check does not succeed
- **WHEN** a change needs the legacy checks and one of them fails, is cancelled, or is skipped
- **THEN** `gate` fails

### Requirement: Scans of the legacy image
The scanners SHALL check the `Dockerfile` and its image for every change that starts the legacy checks, and those of the default branch every week.
They report their findings without failing a run, and scanner coverage MUST remain for whatever is deployed.
A weekly scan of `rewrite` has not been observed yet.

#### Scenario: Weekly scan
- **WHEN** the weekly schedule starts the code scanning workflow
- **THEN** it scans the image of the default branch without a change to it

### Requirement: Native macOS continuous verification
Every night, a workflow SHALL build and test the replacement and run its version command on an Apple Silicon runner with one version of macOS, with native GHCup tools and without Nix, and fail if one of these steps fails.
It MUST also run when a push to `rewrite` changes the pins, the tool versions, or the workflow, because a branch only finds its own caches and those of the default branch.

#### Scenario: Dependency pins change on `rewrite`
- **WHEN** a push to `rewrite` changes `cabal-v2.project`, its freeze file, or `scripts/versions.env`
- **THEN** the macOS workflow runs for `rewrite`, and later runs on other branches restore the caches it saved

### Requirement: Scheduled workflows
The nightly workflows SHALL also start manually, and `gate` does not wait for them.
GitHub stops every schedule after 60 days without activity in the repository.

#### Scenario: Nightly run after a long pause
- **WHEN** GitHub has stopped the schedules
- **THEN** a contributor can still start the comparison with the advisories and the workflow for macOS
