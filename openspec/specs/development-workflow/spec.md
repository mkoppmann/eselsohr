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

### Requirement: Comparison with security advisories
Every night and whenever it is started manually, a workflow SHALL compare the versions of the freeze file, GHC with its runtime system, and Cabal with the advisories of the Haskell Security Response Team, and fail if one of them is affected.
It SHALL also compare the version of the SQLite source inside the pinned `direct-sqlite` with the advisories of Debian, because those for Haskell don’t cover it.
It also runs for a pull request that changes these versions, but `gate` does not wait for it.
`scripts/osv-scanner.toml` names each advisory that does not affect the replacement, with its reason.
SQLite sometimes gets dozens of advisories in a month, so this file instead ignores all of them for the reviewed version until a date, from which on the check fails until someone has reviewed the newer ones.
The check MUST also fail if it does not read every version of the freeze file, or if it does not report the known advisories for old versions of Warp, GHC, Cabal, and SQLite, since a scan that reads nothing also finds nothing.
It does not know defects in other C code that a package contains, unless an advisory names the package, nor those of SQLite that Debian fixed with a patch in a version older than the bundled one, and it does not notice if single advisories are missing in the download.
GitHub stops its schedule after 60 days without activity in the repository.
A run started by the schedule has not been observed yet.

#### Scenario: A pinned version is affected
- **WHEN** an advisory applies to a pinned version and `scripts/osv-scanner.toml` does not list this advisory
- **THEN** the run fails and shows the advisory, the package, and the fixed version if there is one

#### Scenario: The review of SQLite has expired
- **WHEN** the date in `scripts/osv-scanner.toml` is reached, or the pinned `direct-sqlite` contains another version of SQLite that has advisories
- **THEN** the run fails and lists the advisories for this version

#### Scenario: Nothing to compare
- **WHEN** the check can’t read the freeze file or load the advisories
- **THEN** the run fails instead of reporting that it found nothing

### Requirement: Formatting and linting
Every Haskell source in `v2/` SHALL pass Fourmolu 0.20.1.0 with the root `fourmolu.yaml` and HLint 3.10 with its default hints, without broad suppressions.
The sources of the libraries and the executable SHALL also pass HLint with `v2/.hlint.yaml`, which names the modules and functions that only certain modules may use, as the module-authority spec requires.
A comment or pragma in a module MUST NOT turn these restrictions off.

#### Scenario: A violation fails the check
- **WHEN** a v2 source contains a formatting or lint violation
- **THEN** `scripts/check.sh quality` fails

#### Scenario: A restricted import
- **WHEN** a library module or the executable uses a restricted module or function outside the modules named for it
- **THEN** `scripts/check.sh quality` fails

### Requirement: Editor integration
The root `hie.yaml` SHALL let HLS 2.15.0.0 typecheck every v2 source and no source outside `v2/`.
As a language server, HLS starts and stops cleanly, but its behavior inside an editor is not verified.

#### Scenario: Typecheck every replacement source
- **WHEN** a contributor runs `rg --files v2 -g '*.hs' -0 | xargs -0 haskell-language-server-wrapper -j 2`
- **THEN** HLS reports every v2 file worked and zero failures

### Requirement: Native macOS verification
The build, the tests, the version command, the offline build, formatting, linting, and HLS SHALL pass on Apple Silicon macOS from empty Cabal caches, with the Xcode Command Line Tools, GHCup, and no Nix.
The macOS workflow only runs the build, the tests, and the version command.
The other checks last passed there before the move to GHC 9.12.5, with which HLS failed for three test sources; the fix is only verified on Linux.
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

### Requirement: Native Linux continuous integration
Pull requests and pushes to `rewrite` SHALL run Build and Test natively on x86-64 Linux for the `eselsohr-v2` project selected by `cabal-v2.project`, using the pinned GHC and Cabal versions.
The formatting and linting checks MUST run in parallel with Build and Test rather than gating them.
A run MUST NOT report success when a test suite selects no tests.
HLS is not part of these runs.

#### Scenario: Pull request changes replacement source
- **WHEN** a pull request changes a file in `v2/`
- **THEN** a runner builds and tests the replacement package and runs Fourmolu and HLint over every v2 Haskell source
- **AND** a failure in any of these checks fails the run

#### Scenario: Build does not wait for linting
- **WHEN** the workflow starts
- **THEN** the build and test job and the quality jobs start without waiting for each other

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
A newer push to the same branch or pull request SHALL cancel the replacement workflow's in-progress run for the older commit.

#### Scenario: Push twice in quick succession
- **WHEN** a second commit is pushed to a branch while the first commit's run is in progress
- **THEN** the first run is cancelled and the second run proceeds

### Requirement: Cache keys reflect build inputs
The replacement workflows SHALL key their cache of GHC and Cabal by the operating system, the architecture, and the versions of both, and their cache of the dependencies also by the dependency inputs, which are `cabal-v2.project` and `cabal-v2.project.freeze`.
The first cache also contains the list from which GHCup installs these versions, so a run with this cache downloads neither the tools nor the list.
They MUST use the committed dependency pins rather than updating or freezing dependencies before restoring a cache.
A key MUST NOT name inputs, such as a compiler matrix, that the workflow does not have.
Both keys leave out the C compiler and the system libraries of the runner, which GitHub updates under an unchanged name.
No run has used a cache from before such an update yet.

#### Scenario: Dependency pins change
- **WHEN** a commit changes the freeze file or the project file
- **THEN** the run uses a different key for the dependencies and does not reuse a build produced from the old pins

#### Scenario: Warm run
- **WHEN** a run follows another with unchanged inputs on the same platform
- **THEN** it restores GHC, Cabal, and the dependencies and still builds and tests the current source

### Requirement: Scoped legacy jobs
The legacy build and scanning workflows SHALL NOT rebuild the legacy application or its image for changes confined to the replacement.
Legacy-only, shared-configuration, and packaging changes MUST still trigger the checks they need, and scanner coverage MUST remain for deployed artifacts.
Required check names and path filters MUST NOT leave a required check pending forever or let a merge pass without the relevant checks.
A path that is not known to belong to the replacement counts as legacy.
The scanners report their findings without failing the run.
GitHub stops the weekly schedule after 60 days without activity in the repository.
Not observed yet are a weekly scan of `rewrite`, legacy checks that pass on a push to `rewrite`, a pull request from a fork, and one whose base changed.

#### Scenario: Replacement-only change
- **WHEN** a change touches only files in `v2/`
- **THEN** the replacement workflow runs and the legacy application and Docker image are not rebuilt

#### Scenario: Packaging change
- **WHEN** a change touches the `Dockerfile` or other packaging inputs
- **THEN** the image scanning job runs

#### Scenario: Shared configuration change
- **WHEN** a change touches configuration shared by both packages, such as `fourmolu.yaml`
- **THEN** the checks of every package that uses it run

#### Scenario: A needed legacy check does not succeed
- **WHEN** a change needs the legacy checks and one of them fails, is cancelled, or is skipped
- **THEN** the required check `gate` fails

#### Scenario: Weekly scan
- **WHEN** the weekly schedule starts the code scanning workflow
- **THEN** it scans the image of the default branch without a change to it

### Requirement: Native macOS continuous verification
A workflow SHALL run Build, Test, and Version on an actual macOS runner with native GHCup tools and without Nix, every night and whenever it is started manually.
It MUST also run when a push to `rewrite` changes the pins, the tool versions, or the workflow, because a branch only finds its own caches and those of the default branch.
The workflow covers one version of macOS on Apple Silicon, and `gate` does not wait for it.
GitHub stops its schedule after 60 days without activity in the repository.

#### Scenario: Run the macOS workflow
- **WHEN** the macOS workflow is started manually or by its schedule
- **THEN** Build, Test, and Version run natively on macOS and the run fails if any of them fails

#### Scenario: Dependency pins change on `rewrite`
- **WHEN** a push to `rewrite` changes `cabal-v2.project`, its freeze file, or `scripts/versions.env`
- **THEN** the macOS workflow runs for `rewrite`, and later runs on other branches restore the caches it saved
