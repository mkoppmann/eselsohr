# development-workflow Specification

## Purpose
How contributors build, test, and check Eselsohr 2 natively on Linux and macOS, without Nix or a container, and what CI verifies.

## Requirements

### Requirement: One Cabal package
The repository SHALL contain a single Cabal package, `eselsohr`, which builds and passes its tests with the versions of GHC and Cabal in `scripts/versions.env`.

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

### Requirement: Comparison with security advisories
Every night, a workflow SHALL compare the versions of the freeze file, GHC, and Cabal with the advisories of the Haskell Security Response Team, and the SQLite source in `direct-sqlite` with those of Debian.
It MUST fail if one of them is affected, unless `scripts/osv-scanner.toml` names this single advisory and says why it does not matter here.
It also runs for a pull request that changes these versions.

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
Every Haskell source SHALL pass Fourmolu with the root `fourmolu.yaml` and HLint with its default hints, without broad suppressions.
Outside of the tests, HLint also checks with `scripts/module-rules.yaml` which modules may use certain modules and functions, as the [module-authority spec](../module-authority/spec.md) requires.
A comment or pragma in a module MUST NOT turn these restrictions off.

#### Scenario: A restricted import
- **WHEN** a library module or the executable uses a restricted module or function outside of the modules named for it
- **THEN** `scripts/check.sh quality` fails

### Requirement: Linting of Markdown
Every Markdown file except for those that OpenSpec generates SHALL pass markdownlint-cli2 with the rules in `.markdownlint-cli2.yaml`.
These allow lines of any length, because every sentence is one line, and HTML only for images.
Specs get further exceptions for the format of OpenSpec.
A comment in a file MUST NOT turn a rule off.

#### Scenario: Code without a language
- **WHEN** a Markdown file contains a fenced code block without a language
- **THEN** `scripts/check.sh quality` fails and names the line

### Requirement: Links between the documents
In every Markdown file except for those that OpenSpec generates, each relative link, also that of an image, SHALL lead to a file or directory of the repository, and to a heading if it names one.

#### Scenario: Renamed heading
- **WHEN** a heading gets another name, and a Markdown file still links to the old one
- **THEN** `scripts/check.sh quality` fails and names this file and the link

### Requirement: Editor integration
The root `hie.yaml` SHALL let HLS 2.15.0.0 typecheck every Haskell source.
Its behavior inside an editor is not verified.

#### Scenario: Typecheck every source
- **WHEN** a contributor runs `rg --files -g '*.hs' -0 | xargs -0 haskell-language-server-wrapper -j 2`
- **THEN** HLS reports every file worked and zero failures

### Requirement: Native macOS verification
The build, the tests, the version command, the offline build, Fourmolu, HLint, and HLS SHALL pass on Apple Silicon macOS with the Xcode Command Line Tools, GHCup, and no Nix.
The workflow for macOS runs only the build, the tests, and the version command.
The other checks last passed there before the move to GHC 9.12.5.
HLS then failed for three test sources, and the fix is only verified on Linux.
No platform besides this one and x86-64 Linux is verified.

#### Scenario: Fresh macOS checkout
- **WHEN** a contributor on Apple Silicon macOS installs the native tools, runs `cabal update`, and runs the checks with empty Cabal caches
- **THEN** every command succeeds and the solved plan matches the freeze file

### Requirement: Specifications and changes in OpenSpec
Implemented and verified behavior SHALL be specified in `openspec/specs/`, and planned or unfinished work by one change per milestone in `openspec/changes/`.
All of them pass `openspec validate --all --strict`, and OpenSpec can archive the delta specs of each change.
A requirement in `openspec/specs/` MUST NOT have more than 500 characters before its scenarios, because people read it.

#### Scenario: Complete a milestone
- **WHEN** a change’s tasks and exit review are complete
- **THEN** it is archived, and its delta specs become part of the main specs

#### Scenario: Delta that doesn’t fit
- **WHEN** a change modifies a requirement that the main spec doesn’t contain
- **THEN** `scripts/check.sh specs` fails and names it

#### Scenario: Long requirement
- **WHEN** a requirement in `openspec/specs/` has 501 characters
- **THEN** `scripts/check.sh specs` fails and names it

### Requirement: Builds during further work
`scripts/check.sh build` SHALL build and test a copy of the sources as they were when it started.
It MUST refuse to start while another build uses this copy.

#### Scenario: Edit during a build
- **WHEN** a source changes while `scripts/check.sh build` runs
- **THEN** its result is that of the older sources

### Requirement: Tests of the tests
`scripts/check.sh mutations` SHALL break a copy of the sources with each given command, and show whether a test suite notices the mistake.
It MUST fail if the suite misses one, and if the comparison means nothing, because the tests fail without a mistake, the command changes nothing, or the result doesn’t compile.

#### Scenario: Unnoticed mistake
- **WHEN** the test suite passes with one of the mistakes
- **THEN** the script shows what this command changed and fails

### Requirement: Native Linux continuous integration
Pull requests and pushes to the default branch SHALL build and test Eselsohr 2 natively on x86-64 Linux with the pinned GHC and Cabal, and in a parallel job check the formatting, the lints, and the specs.
A run MUST NOT succeed if one of these checks fails, or if a test suite selects no tests.
HLS is not part of these runs.

#### Scenario: A suite selects no tests
- **WHEN** a test suite runs with a pattern that matches none of its tests, or without any tests
- **THEN** it reports that no test is selected and fails

### Requirement: Required check
A pull request SHALL only be merged into the default branch once `gate` has passed for its last commit.
`gate` MUST fail if the job for the build and the tests or the one for the formatting, the lints, and the specs fails, is cancelled, or is skipped.

#### Scenario: A job is skipped
- **WHEN** one of these jobs doesn’t run for a pull request
- **THEN** `gate` fails, and GitHub refuses the merge

### Requirement: Least-privilege workflow permissions
The workflows SHALL use read-only default token permissions.
Pull request jobs MUST NOT receive publication credentials.

#### Scenario: Inspect workflow permissions
- **WHEN** the workflow definitions are inspected
- **THEN** the default token permissions are read-only and no pull request job references a publication secret

### Requirement: Cancellation of superseded runs
A newer push to the same branch or pull request SHALL cancel the run of the workflow `ci` for the older commit.

#### Scenario: Push twice in quick succession
- **WHEN** a second commit is pushed to a branch while the run for the first one is in progress
- **THEN** the first run is cancelled and the second run proceeds

### Requirement: Cache keys reflect build inputs
The workflows SHALL use the committed pins unchanged.
Except for releases, those with Cabal SHALL key their cache of GHC, Cabal, and GHCup’s list of versions by operating system, architecture, and both versions, and that of the dependencies also by the project and freeze file.
The one for Nix SHALL key its cache by the platform, `flake.lock`, and the Nix files for the dependencies.
No key covers the C compiler and libraries of the runner, and no run is known to have met their update.

#### Scenario: Dependency pins change
- **WHEN** a commit changes the freeze file or the project file
- **THEN** the run doesn’t reuse the dependencies that were built from the old pins

#### Scenario: Warm run
- **WHEN** a run follows another with unchanged inputs on the same platform
- **THEN** it restores GHC, Cabal, and the dependencies and still builds and tests the current source

### Requirement: Native macOS continuous verification
Every night, a workflow SHALL build and test Eselsohr 2 and run its version command on an Apple Silicon runner with one version of macOS, with native GHCup tools and without Nix, and fail if one of these steps fails.
It MUST also run when a push to the default branch changes the pins, the tool versions, or the workflow, because other branches only find their own caches and those of this one.

#### Scenario: Dependency pins change on the default branch
- **WHEN** a push to the default branch changes `cabal.project`, its freeze file, or `scripts/versions.env`
- **THEN** the macOS workflow runs for it, and later runs on other branches restore the caches it saved

### Requirement: Scheduled workflows
The nightly workflows SHALL also start manually, and `gate` does not wait for them.
GitHub stops every schedule after 60 days without activity in the repository.

#### Scenario: Nightly run after a long pause
- **WHEN** GitHub has stopped the schedules
- **THEN** a contributor can still start the comparison with the advisories and the workflow for macOS

### Requirement: Version 1 stays available
The README SHALL link to the last commit of version 1, `0ea57063ffea77251e83331b81a1fe87cf4294f0`, for readers who want to see the code base before LLMs touched it.

#### Scenario: Look at version 1
- **WHEN** a reader follows the link in the README
- **THEN** GitHub shows the files of version 1, which the default branch no longer contains
