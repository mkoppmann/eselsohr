# Tasks

1.1 is one pull request, and 2.1 to 2.3 are another, which starts once `remove-version-1` and `add-native-deployment` are archived.

## 1. Preparation

- [ ] 1.1 Work with any name of the default branch.
  - Goal: the author can rename `rewrite` at any time afterward, without a pull request.
  - Scope: the triggers of the workflows, which then name both `main` and `rewrite`; `rewrite.yml`, which becomes `ci.yml`, with its badge and links; `scripts/pull-request.sh`; the address of the flake for users; “default branch” instead of `rewrite` in comments, in `AGENTS.md`, where `main` is only frozen while it isn’t the default branch, and directly in the main specs.
  - Non-goals: the limits in `AGENTS.md`.
  - Dependencies: 1.1 of `remove-version-1`.
  - Checks: `gate`; `scripts/pull-request.sh list`; a search for `rewrite`.

## 2. Cutover

- [ ] 2.1 Rename the package and move it to the root.
  - Goal: the root is a usual Cabal project called `eselsohr`.
  - Scope: a commit for the names and the version, and one for the move, both with the README and `OPERATING.md`, whose commands the tests run.
  - Dependencies: no other open pull request touches `v2/`.
  - Checks: `scripts/check.sh`; HLS reports every source; the workflows `nix`, `release`, and `macos`; `scripts/screenshots.js`; a search for `v2` outside of `openspec/` finds only bearers, their hash, and versions of actions.
  - Security: the lints still find each kind of restricted code, and stored hashes stay the same.
- [ ] 2.2 Review the result in a fresh checkout with nothing but the README.
- [ ] 2.3 Update the specs, and open the pull request for the author.
  - Scope: the requirements that a search for `v2/`, `cabal-v2`, `eselsohr-v2`, and `replacement` finds, copied from the main specs only now, after renaming the scenario “Typecheck every replacement source” there, because an archive can’t; `AGENTS.md` with the fulfilled limit, `openspec/config.yaml`, and active changes; the decision `name-and-version`; the archive.
  - Checks: `scripts/check.sh specs` and every relative link after the archive.
  - The description lists what [only the author can do](design.md#what-only-the-author-can-do), and the label `blocked` keeps others from merging it.
