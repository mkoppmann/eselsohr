# Tasks

These are outlined slices; before `/opsx:apply`, expand the next slice into bounded tasks as the project's task rules require.

## 1. Native Linux workflow

- [x] 1.1 Add `rewrite.yml` with pinned GHC and Cabal, explicit `cabal-v2.project` selection, a job for Build, Test, and Version, and a parallel job for Fourmolu, HLint, and Specs; verified by `scripts/check.sh` and by [run 51634873769](https://github.com/mkoppmann/eselsohr/actions/runs/51634873769) on `rewrite`, in which both jobs started at the same time and the suites passed with 64, 136, and 216 tests.
- [x] 1.2 Set read-only default token permissions, keep publication credentials out of pull request jobs, and cancel superseded runs of a branch or a pull request; verified by inspecting the workflow, which grants `contents: read` by default, `security-events: write` only to the image scan, and references no secret, and by newer pushes cancelling [run 51676065915](https://github.com/mkoppmann/eselsohr/actions/runs/51676065915) of a pull request and [run 51682941609](https://github.com/mkoppmann/eselsohr/actions/runs/51682941609) of `rewrite`.
- [x] 1.3 Cache dependencies with keys for the operating system, architecture, compiler, Cabal version, and the committed pins; verified by a cold and a warm run.
  The cold [run 51674977467](https://github.com/mkoppmann/eselsohr/actions/runs/51674977467) took 7.3 minutes, of which the dependencies took 267 seconds and the installation of GHC and Cabal about 2 minutes.
  The warm [run 51676118766](https://github.com/mkoppmann/eselsohr/actions/runs/51676118766) took 3.3 minutes, of which the dependencies took 2 seconds, and it still built and tested the current source.
  After the pins changed with GHC 9.12.5, [run 51711366984](https://github.com/mkoppmann/eselsohr/actions/runs/51711366984) of the pull request found no cache, built the dependencies in 205 seconds, and saved them under the new key.
  [Run 51712303067](https://github.com/mkoppmann/eselsohr/actions/runs/51712303067) of the push to `rewrite` had to do the same, because GitHub hides the cache of a pull request from other branches.
- [x] 1.4 Fail a run whose test suite selects no tests; verified by `SuiteTests`, and by all three suites and `scripts/check.sh build` failing with a pattern that matches nothing.
- [x] 1.5 Move to a GHC that contains the fix of GHC issue 26324, as described under [Compiler version](design.md#compiler-version), and let the SQLite test suite use several cores again; verified on x86-64 Linux by `scripts/check.sh`, by a freeze diff that only changes packages shipped with GHC, and by HLS 2.15.0.0 typechecking all 58 sources, and on Apple Silicon macOS by [run 51710452784](https://github.com/mkoppmann/eselsohr/actions/runs/51710452784).
  On macOS, HLS compiles too, but it was only tried before the test entry point became a library, and typechecked 55 of the 58 sources in [run 51704915269](https://github.com/mkoppmann/eselsohr/actions/runs/51704915269).

## 2. Scoped legacy jobs

- [x] 2.1 Call `ci.yml` and `code-scanning.yml` from `rewrite.yml` only for changes outside the replacement, so that v2-only changes do not rebuild the legacy application or image; verified by a run for each row of the trigger matrix in the design.
  A change of `v2/` skipped both in [run 51683353761](https://github.com/mkoppmann/eselsohr/actions/runs/51683353761), which passed `gate` after 3 minutes.
  A change of `src/`, of `fourmolu.yaml`, and of `Dockerfile` started both in [run 51683831382](https://github.com/mkoppmann/eselsohr/actions/runs/51683831382), [run 51685563453](https://github.com/mkoppmann/eselsohr/actions/runs/51685563453), and [run 51685725028](https://github.com/mkoppmann/eselsohr/actions/runs/51685725028).
  The change of the workflows themselves passed every job in [run 51678733325](https://github.com/mkoppmann/eselsohr/actions/runs/51678733325), in which the legacy build took 31 minutes and the image scan 13.
  HLint stopped the build for `src/`, and newer pushes cancelled the other two.
  The legacy build and the image scan completed once more in [run 51699258614](https://github.com/mkoppmann/eselsohr/actions/runs/51699258614).
  A change of `build.yml`, `macos.yml`, and `v2/` skipped both in [run 51713235347](https://github.com/mkoppmann/eselsohr/actions/runs/51713235347).
- [x] 2.2 Confirm that scanner coverage remains for deployed artifacts and that the required check leaves no dead end or unchecked merge; verified by the same runs.
  Hadolint and Trivy completed for the changes of `src/` and `Dockerfile`, and the Fourmolu checks of both packages passed for the change of `fourmolu.yaml`.
  Build and Quality passed again for the change of the workflows, which every package shares.
  `gate` failed after HLint rejected the change of `src/`, and after the legacy build for `Dockerfile` was cancelled.
  The legacy checks have not passed on a push to `rewrite` yet: in [run 51683251184](https://github.com/mkoppmann/eselsohr/actions/runs/51683251184), the installation of GHC failed because of an unavailable download, and newer pushes cancelled the image scan in this run, and the build and the image scan in [run 51703432649](https://github.com/mkoppmann/eselsohr/actions/runs/51703432649).
  The weekly scan from `rewrite`, a pull request from a fork, and one whose base changed have not been observed either.

## 3. Native macOS workflow

- [x] 3.1 Add a manual or scheduled macOS workflow running Build, Test, and Version with native GHCup tools and no Nix; verified by [run 51695075813](https://github.com/mkoppmann/eselsohr/actions/runs/51695075813) on the Apple Silicon image `macos-26`, in which the suites passed with 91, 139, and 217 tests and Version printed `eselsohr-v2 0.1.0.0`.
  Its first attempt started without a cache and took 12.8 minutes, of which the installation of GHC and Cabal took 5.1 and the dependencies 6.4.
  The second attempt restored the dependencies in a few seconds and took 6.8 minutes, of which the installation took 5.6, and it still built and tested the current source.
  A temporary trigger for pushes started this run, because GitHub accepts a schedule or a manual start only for a workflow on the default branch.
  After the merge, manual starts passed for `rewrite` in [run 51703438743](https://github.com/mkoppmann/eselsohr/actions/runs/51703438743) and for a branch in [run 51703748144](https://github.com/mkoppmann/eselsohr/actions/runs/51703748144).
  The schedule started [run 51709459091](https://github.com/mkoppmann/eselsohr/actions/runs/51709459091) for `rewrite` in the first night, in which the suites passed with 106, 139, and 226 tests.

## 4. Cloud sessions

- [x] 4.1 Check a fresh cloud session: `ghc`, `cabal`, `fourmolu`, `hlint`, and `openspec` have the versions in `scripts/versions.env`, and `scripts/check.sh` passes.
  The setup ran out of time after 57 of 84 dependencies, and the first build needed another 185 seconds for the rest; afterward, Quality took 16 seconds, Specs less than one, Build 22, and Test 15.
- [x] 4.2 Run GHC from its unpacked archive, since its installation takes more than a minute, and update the package index meanwhile, since the environment is only cached if its setup ends within about five minutes; verified by running `scripts/cloud-setup.sh` without an installed toolchain or Cabal state, which ended after 246 seconds with all 84 dependencies, and by `scripts/check.sh` passing afterward.
  Another run needed 266 of the 270 seconds, although the system packages were installed already, so a slower machine leaves the last dependencies to the first build.

## 5. Review

- [x] 5.1 Review M2's CI part: local checks exercise the intended package, cache keys reflect actual inputs, and every claim rests on observed runner results; record unverified platforms and cases.
  - Local checks: the plan contains `eselsohr-v2` as its only local package, no legacy package, and exactly the versions of the freeze file.
    `scripts/check.sh` passes with GHC 9.12.5 and runs the same number of tests as CI, all 58 sources go through Fourmolu, and with GHC 9.10.3 the solver stops at the pinned `base`.
    Its search for whitespace errors only saw uncommitted changes and could never fail in CI; it now covers the committed files too.
  - Cache keys: the logs show the label of the runner, the architecture, both versions, and the same hash of the pins on both platforms.
    With a restored cache, only the components of `eselsohr-v2` are built.
    The requirement also covered the legacy workflow, which still resolves its dependencies before it restores its cache, and now names the replacement workflows.
  - Claims: no run had shown that broken code in `v2/` fails `gate`.
    In [run 51713235347](https://github.com/mkoppmann/eselsohr/actions/runs/51713235347), an unformatted source failed `quality`, a broken test and two suites without a selected test failed `build`, and `gate` failed with them.
    The main spec still promised all checks on macOS, although HLS, formatting, linting, and the offline build last passed there before the move to GHC 9.12.5, and now says so.
  - Unverified: the cases listed under 2.2, a cache that is older than the image of its runner, these four checks on macOS, and platforms other than x86-64 Linux and Apple Silicon macOS 26.
