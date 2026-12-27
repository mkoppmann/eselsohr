# Repository structure

## Directories

| Path | Content |
| --- | --- |
| `src/`, `persistence/`, `runtime/`, `fetch/`, `web/`, `app/` | the [components](architecture.md#components) of the application |
| `test*/` | the tests, see [below](#tests-and-checks) |
| `docs/` | guides for operators, and explanations for those who want to understand the code |
| `openspec/` | what Eselsohr does, and the plans for changes, see [below](#specs-and-changes) |
| `contrib/` | the files for systemd, nginx, and Caddy |
| `nix/`, `flake.nix` | the package, the NixOS module, and the container image, with their tests |
| `scripts/` | checks and other tools, each with an explanation at its top |
| `.github/workflows/` | what GitHub runs |
| `.agents/`, `.claude/` | instructions for coding agents, which OpenSpec generates |

The [README](../README.md) is for everybody who wants to try Eselsohr, the guides for [installing](installing.md) and [operating](operating.md) are for those who run it, and [AGENTS.md](../AGENTS.md) for those who change the code, whether people or agents.

## Reading the code

Each module begins with a comment on its purpose and on what a caller has to know.
This order leads from the rules to the pages:

1. [`Capability`](../src/Eselsohr/Capability.hs) and [`Authorization`](../src/Eselsohr/Authorization.hs) decide what a link permits.
2. [`Store`](../src/Eselsohr/Store.hs) lists everything that a link can do.
3. [`Authority`](../persistence/Eselsohr/Store/SQLite/Internal/Authority.hs) and [`Articles`](../persistence/Eselsohr/Store/SQLite/Articles.hs) check and execute it in a transaction.
4. [`Answer`](../web/Eselsohr/Web/Answer.hs), [`Handler`](../web/Eselsohr/Web/Handler.hs), and [`BearerPage`](../web/Eselsohr/Web/BearerPage.hs) lead from a request to a page.
5. [`Main`](../app/Main.hs) puts everything together.

## Tests and checks

`cabal test all` runs five suites:

- `test/` tests the domain, often with random values.
- `test-sqlite/` tests `persistence/` and `runtime/` with real files.
- `test-fetch/` tests `fetch/` with invented websites on local ports.
- `test-web/` tests the pages and the server: each page in a module of its own, whole visits in `FlowTests.hs`, and what holds for every route in `ServerTests.hs`.
- `test-app/` runs the built executable as an operator does, with a module for each command.

`test-support/` is a library for them.

`scripts/check.sh` runs these tests, and also checks the formatting, the lints, and the specs.
The workflow [ci](../.github/workflows/ci.yml) does the same for each pull request, which can only be merged after its job `gate` has passed.
The others run on a schedule, for certain changes, or for a new version:

- [nix](../.github/workflows/nix.yml) tests the NixOS module, the reverse proxies, and the fetching of titles in virtual machines, and also the container image and the service for systemd.
- [macos](../.github/workflows/macos.yml) runs the tests on macOS every night, with the same [steps](../.github/workflows/build.yml) as ci.
- [advisories](../.github/workflows/advisories.yml) compares the dependencies with published vulnerabilities every night.
- [release](../.github/workflows/release.yml) builds the executable for a release.
- [scorecards](../.github/workflows/scorecards.yml) rates the security practices of the repository.

## Specs and changes

The project uses [OpenSpec](https://github.com/Fission-AI/OpenSpec):

- [specs/](../openspec/specs/) describes the current behavior, with one spec for each topic.
- [changes/](../openspec/changes/) contains the planned changes, each with its reason, design, and tasks, and the finished ones in `archive/`.
- `decisions/` contains questions to the author, as long as they are open.

A pull request that changes the behavior also changes the specs.

## Dependencies

`eselsohr.cabal` names the direct dependencies of each component, and `cabal.project.freeze` pins the version of every package.
`scripts/versions.env` pins GHC, Cabal, and the other tools, and `flake.lock` the packages for Nix.
After a change of the package, its dependencies, or `flake.lock`, `scripts/update-nix.sh` updates the generated files in `nix/`.
