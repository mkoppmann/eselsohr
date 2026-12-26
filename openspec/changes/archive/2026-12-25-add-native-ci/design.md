# Design

## Context

The replacement builds and tests on x86-64 Linux and Apple Silicon macOS with the pinned GHC and Cabal, and its formatting and linting checks pass on both platforms.
HLS typechecks every source on Linux.
The [replacement workflow](https://github.com/mkoppmann/eselsohr/blob/ec42d3dd317cb7628d44ee882a0a8306a7b75b6d/.github/workflows/rewrite.yml) runs all of them except HLS on Linux, for pull requests and pushes to `rewrite`.
They cover the current domain, policy, and SQLite work; SQLite integration uses the bundled engine and needs no separate system SQLite development package.
On macOS, the local verification also passed from empty Cabal caches, and the SQLite test executable links no SQLite library.

The legacy [CI workflow](https://github.com/mkoppmann/eselsohr/blob/ec42d3dd317cb7628d44ee882a0a8306a7b75b6d/.github/workflows/ci.yml) ran on pushes to `main`, which is frozen, so changes to the legacy package on `rewrite` were not checked at all.
Without a cache its build took between 26 and 30 minutes, and its structure is costly:

- The build waits for HLint before starting.
- It updates and freezes dependencies before restoring the cache, so the cache key follows whatever the index offers that day rather than committed pins.
- Its cache key includes `${{ matrix.ghc }}` although the workflow has no compiler matrix.
- It generates Haddock, a static install, and artifacts on every push.
- It targets the legacy package, whose GHC 9.8 constraint does not solve with the replacement's toolchain.

The legacy [code scanning workflow](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/.github/workflows/code-scanning.yml) builds the Docker image for Trivy, which took about 13 minutes, on pushes and pull requests to `main` and once a week from the default branch.

## Goals / Non-Goals

**Goals:**

- Fast native feedback for the replacement on every push and pull request, with honest cache inputs.
- No redundant legacy work for replacement-only changes, without losing scanner coverage of deployed artifacts.
- A recurring check of the promised second platform.

**Non-Goals:**

- Promising a feedback duration; a few-minute warm build is a target, not a measured prediction.
- Treating a Nix build as evidence for the native path.

## Decisions

### A separate workflow for the replacement

Add a new workflow for `v2/` rather than reworking the legacy `ci.yml` first.
The legacy workflows stay in place until the new one has demonstrated the required coverage on an actual runner; only then are their triggers narrowed.
This keeps each step reviewable and avoids a window in which neither package is checked.

### Parallel quality and build jobs

Run Build and Test in one job and the Fourmolu and HLint checks in parallel jobs, using the commands and tool versions from the Verification vocabulary.
The legacy workflow's build waits for HLint, which delays the more expensive feedback without making it more trustworthy.
A run must fail if a suite selects no tests, which Tasty reports as success.
All suites therefore start through a shared entry point that fails if the tree and the test pattern leave nothing to run.
It is a private library, because HLS doesn’t find a module whose directory belongs to several components.
Searching the output in `scripts/check.sh` would need no Haskell, but it depends on Tasty’s wording and doesn’t protect a filtered run of a single suite.

### Committed pins and honest cache keys

The project file and its freeze file pin the Hackage index state and the complete dependency solution.
CI uses those pins and does not run `cabal update` followed by `cabal freeze` to select new versions on each run; pins change only through a deliberate update.
Cache keys include the operating system, architecture, compiler, Cabal version, and dependency inputs, and omit inputs the workflow does not have.
The dependency inputs are the project file and the freeze file.
The package description is left out, because a new module in it would cost a build of every dependency.
A new dependency also changes the freeze file; if that is forgotten, its package is built again on every run, but nothing outdated is reused.
The cache contains only Cabal’s store, so the replacement itself is always built from the current source.
The version of the runner image is left out as well, because GitHub updates it under the same name, and a key with it would cost a build of every dependency each time.
Libraries compiled by an earlier C compiler of the same system release are therefore reused, as on any development machine; no run with a newer image than its cache has been observed yet.
There is no fallback to the store of older pins.
Cabal identifies the packages in it by their inputs and would not confuse them, but the outdated ones would be carried from cache to cache.

### Least privilege and cancellation

Default token permissions are read-only, and pull request jobs carry no publication credentials.
A newer push cancels superseded runs for the same branch or pull request, since their results no longer describe the code under review.

### Expensive work on separate events

Keep Haddock, release artifacts and static linking, packaging, optional Nix checks, and wider compiler or platform matrices on suitable main, scheduled, or tag jobs.
Those jobs are outside this change; they follow the compiler, SQLite, and deployment choices they consume.
An optional Nix check must build the same package; do not leave the native path untested because Nix happens to build.

| Existing mechanism | Classification | Reason |
| --- | --- | --- |
| CI | REPLACE | Native fast feedback, honest cache inputs, expensive work on separate events. |

### Scoping the legacy jobs

`rewrite.yml` calls `ci.yml` and `code-scanning.yml` as reusable workflows if a change touches anything outside the replacement, and `gate` requires their success in that case.
With path filters on separate workflows, a merge could pass while a legacy check fails, because the ruleset only requires `gate`.
Requiring the legacy jobs by name would leave them pending on every change that a filter skips, and it needs a change of the ruleset, which stays with the author.

The paths that belong to the replacement are listed, not those of the legacy package.
A file that nobody thought of, or a comparison that fails, therefore runs the legacy checks instead of skipping them.
A list per check would avoid the image build for a change of `fourmolu.yaml`, but such changes are too rare to pay for it.

| Change | Quality and build | Legacy CI and image scan |
| --- | --- | --- |
| Only `v2/`, its project files, `build.yml`, `macos.yml`, specs, scripts, or agent instructions | runs | skipped |
| Legacy sources, such as `src/` | runs | runs |
| Shared configuration, such as `fourmolu.yaml`, or any other workflow | runs | runs |
| Packaging, such as `Dockerfile` or `.dockerignore` | runs | runs |

A pull request that is based on another one is compared with `rewrite` as well.
GitHub keeps its result when its base changes, so a comparison with the other branch would let the changes of that branch pass unchecked.

The legacy Fourmolu and HLint jobs use pinned versions, since a new release would otherwise fail `gate` without a change, and cover only the legacy sources.

The image is still scanned once a week, since new vulnerabilities appear without a change.
This run starts from the default branch, whose legacy application is the one on `main`.
GitHub stops it after 60 days without activity in the repository.
The last scan of `main` was on 2026-08-07, 64 days after its last commit.
The workflow is enabled again, but no scheduled scan of `rewrite` has been observed yet.
Both scanners report to the code scanning alerts and don’t fail on a finding, so `gate` shows that a scan took place, not that it found nothing.

### Compiler version

GHC 9.12.5, because it contains the fix of [GHC issue 26324](https://gitlab.haskell.org/ghc/ghc/-/issues/26324) and can be used with HLS, which the development-workflow spec requires.
With several capabilities, a thread that waits for a thunk under evaluation in another thread may otherwise never wake up.

| Release | Fix of the lost wakeup | HLS 2.15.0.0 | Result |
| --- | --- | --- | --- |
| 9.10.3 | missing, and there is no later 9.10 release | published build | replaced |
| [9.12.4](https://downloads.haskell.org/ghc/9.12.4/docs/users_guide/9.12.4-notes.html) and [9.14.1](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/9.14.1-notes.html) | included | published build | rejected, because they lack later fixes for black holes and for a missing memory barrier on processors such as Apple Silicon |
| [9.12.5](https://downloads.haskell.org/ghc/9.12.5/docs/users_guide/9.12.5-notes.html) | included, with the later fixes | has to be compiled | chosen |
| [9.14.2](https://downloads.haskell.org/ghc/9.14.2/docs/users_guide/9.14.2-notes.html) | included, with the later fixes | doesn’t compile, because `hie-bios` 0.21 doesn’t support it | next |

9.14 is the [first series with long-term support](https://www.haskell.org/ghc/blog/20250702-ghc-release-schedules.html), so move to 9.14.2 or later once HLS supports it.
In a trial, the replacement built with 9.14.2 and passed its tests after its own bounds were adjusted, without overriding those of a dependency.

`ghcup compile hls --source-dist 2.15.0.0 --ghc 9.12.5` compiles HLS in about 20 minutes on four cores.

The release notes decide this, since the hang is too rare for a test.
With four capabilities, the web test suite hung in 2 of 952 runs with 9.10.3 and in none of 1883 with 9.12.5, which fits the fix but could also be chance.

### macOS workflow

`macos.yml` runs Build, Test, and Version on an Apple Silicon runner with GHCup and without Nix, every night and whenever it’s started for a branch.
Both this workflow and `rewrite.yml` call `build.yml`, since a copy of its steps would sooner or later check something other than the Linux job.

`gate` doesn’t wait for macOS, as the author decided.
A slow or unreliable run would hold up every pull request, and a nightly run narrows a failure down to the merges of one day.
This can change once the nightly runs of a few weeks have only failed because of defects in the code.
A weekly run would usually start without a cache, since GitHub deletes those that weren’t used for seven days.
A change that depends on the platform is checked on its branch before the merge.
Its schedule stops after 60 days without activity as well, which matters less, since nothing changes meanwhile.

The runner is named by its version, because `macos-latest` would move to another system without a commit, and the cache key would not show it.

### Automatic merges

`scripts/pull-request.sh open` asks GitHub to merge the pull request once `gate` is green, because the event that CI has finished doesn’t always arrive.
GitHub knows neither the label `blocked` nor that some pull requests wait for the workflow `nix`, so the script doesn’t ask for these, and withdraws the request before each push.

## Risks / Trade-offs

- [A local YAML review looks like a pass] → Count only the results of actual GitHub runs.
- [A cache restores a build that no longer matches its inputs] → Key caches by every input listed above and observe cold and warm runs before recording any duration.
- [The path list silently permits unchecked merges] → List only the paths of the replacement, let `gate` accept skipped legacy jobs only if the list says so, and observe a run for each change category.
- [The legacy build resolves its dependencies anew and can fail without a change] → Accept it for changes that affect the legacy application, since repairing its dependencies is no goal; the cutover removes it.
- [A push to `rewrite` cancels the legacy checks of the previous one and may skip its own] → Accept it, since `gate` has already covered each pull request; only the combination of several merges goes unchecked.
- [Pinning improves repeatability, not dependency trust] → Review pin updates deliberately.
- [Only OpenSpec itself is pinned, and npm chooses the versions of its dependencies on each run] → Accept it, since npm runs no installation scripts, and a lock file would be one more set of pins to maintain. In CI, its job only has a read-only token, but cloud sessions run the same code and may push to branches.
- [The weekly scan stops when the repository rests, although new vulnerabilities still appear] → Accept it, since a workflow that enables itself again needs a token with write access; enable it on the Actions page after a longer pause.

## Open Questions

- Which platforms and compiler versions the project supports beyond the verified pair is a human choice, to be settled by what CI proves affordable.
