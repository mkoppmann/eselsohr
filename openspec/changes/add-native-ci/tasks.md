# Tasks

These are outlined slices; before `/opsx:apply`, expand the next slice into bounded tasks as the project's task rules require.

## 1. Native Linux workflow

- [x] 1.1 Add `rewrite.yml` with pinned GHC and Cabal, explicit `cabal-v2.project` selection, a job for Build, Test, and Version, and a parallel job for Fourmolu, HLint, and Specs; verified by `scripts/check.sh` and by [run 51634873769](https://github.com/mkoppmann/eselsohr/actions/runs/51634873769) on `rewrite`, in which both jobs started at the same time and the suites passed with 64, 136, and 216 tests.
- [ ] 1.2 Set read-only default token permissions, keep publication credentials out of pull request jobs, and cancel superseded runs; verified by workflow inspection and an actual run cancelled by a newer push.
  A newer push to the same pull request cancelled [run 51672079481](https://github.com/mkoppmann/eselsohr/actions/runs/51672079481).
  Pushes to `rewrite` are grouped by commit and never cancelled, although the spec requires cancellation for branches as well; one of the two needs a correction.
- [ ] 1.3 Cache dependencies with keys for the operating system, architecture, compiler, Cabal version, and dependency inputs, using the committed pins; verified by observed cold and warm runs showing useful cache reuse without a stale build, recording durations only after observing them.
  The cold run 51634873769 took 6.5 minutes, of which the dependencies took 221 seconds and the installation of GHC and Cabal about 2 minutes.
  The warm [run 51671647210](https://github.com/mkoppmann/eselsohr/actions/runs/51671647210) took 2.6 minutes, of which the dependencies took 3 seconds.
  After a change of the pins, `restore-keys` still restores the store built from the old ones, although the spec rules out its reuse; one of the two needs a correction.
- [ ] 1.4 Fail a run whose test suite selects no tests; Tasty reports success for an empty selection, and nothing in `scripts/check.sh` or the workflow notices it.

## 2. Scoped legacy jobs

- [ ] 2.1 After task 1.1 is green on an actual runner, narrow the triggers and paths of `ci.yml` and `code-scanning.yml` so that v2-only changes do not rebuild the legacy application or image; verified by a trigger matrix for v2-only, legacy-only, shared-configuration, and packaging changes checked against actual runs.
- [ ] 2.2 Confirm that scanner coverage remains for deployed artifacts and that required check names and path filters leave no dead end or unchecked merge; verified by inspecting the matrix and actual runs, and by re-running the relevant Build and Quality commands when shared configuration changes.

## 3. Native macOS workflow

- [ ] 3.1 Add a manual or scheduled macOS workflow running Build, Test, and Version with native GHCup tools and no Nix; verified by an actual macOS runner result, not Linux emulation, and Diff checks, reporting the verification as pending if no runner is available.

## 4. Cloud sessions

- [x] 4.1 Check a fresh cloud session: `ghc`, `cabal`, `fourmolu`, `hlint`, and `openspec` have the versions in `scripts/versions.env`, and `scripts/check.sh` passes.
  The setup ran out of time after 57 of 84 dependencies, and the first build needed another 185 seconds for the rest; afterward, Quality took 16 seconds, Specs less than one, Build 22, and Test 15.
- [x] 4.2 Install GHC without its documentation, update the package index during that, and compile the dependencies with Cabal’s semaphore, since the environment is only cached if its setup ends within about five minutes; verified by running `scripts/cloud-setup.sh` without an installed toolchain or Cabal state, which ended after 270 seconds with 72 of 84 dependencies, and by the complete `scripts/check.sh` passing afterward in 125 seconds.

## 5. Review

- [ ] 5.1 Review M2's CI part: local checks exercise the intended package, cache keys reflect actual inputs, and every claim rests on observed runner results; record unverified platforms and cases.
