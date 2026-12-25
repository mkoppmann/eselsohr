# Design

## Context

The legacy [eselsohr.cabal](../../../eselsohr.cabal) targets GHC 9.8 with `base ^>=4.19.1.0`, and its executable is `eselsohr-exe`.
With the GHC of the replacement, the root `cabal build` and `cabal test` dry runs exit 1 with Cabal-7107, because the base constraint excludes its `base`; the intended GHC 9.8 build is unverified.
The replacement is the independent `eselsohr-v2` package in `v2/`, selected by `cabal-v2.project` and pinned by `cabal-v2.project.freeze`.
The root [hie.yaml](../../../hie.yaml) maps the v2 components through `cabal-v2.project` and gives source outside `v2/` a `none` cradle.
The legacy package also brings [CI](../../../.github/workflows/ci.yml) and [code scanning](../../../.github/workflows/code-scanning.yml) workflows that build it.

## Goals / Non-Goals

**Goals:**

- One application whose root build, tests, and quality checks pass.
- Reviewable steps whose diffs show either a move or a removal, not both mixed with behavior changes.

**Non-Goals:**

- Preserving legacy code as reference material in the tree; a tag keeps it available.

## Decisions

### Separate changes in a fixed order

Cut over in separate changes: move the replacement to the root without behavior changes; remove now-unused legacy code; prune dependencies, scripts, and workflows; update or remove documentation that no longer describes the code.
The move keeps the existing dependency pins and Hackage index state, so the solved plan differs only by the removed legacy package.
Do not mix feature work or opportunistic upgrades into cutover.

### A dedicated cutover branch

Use normal Code on a dedicated cutover branch.
Avoid parallel branches changing paths during cutover, because path moves conflict with almost every other change.
A mechanically large deletion is acceptable if ownership and lack of consumers are clear.

### Version 1 stays available behind a tag

When the replacement takes the place of version 1, the author wants to point readers to the code base as it was before LLMs touched it.
The tag `eselsohr-1` marks this state, which is `0ea57063ffea77251e83331b81a1fe87cf4294f0`, the last commit on `main` before the cutover and the one that the rewrite started from.
A later commit wouldn’t do, because the rewrite also changed files of version 1, such as the README and the flake.
A branch would keep the commit too, but it can move, and it suggests that version 1 still gets changes.

The author sets the tag, because agents don’t create any, and also merges the cutover.
The description of its pull request therefore asks for the tag before the merge, so the README never links to a missing one, and the work on the cutover doesn’t wait for it.

### Specs and documentation follow the code

Every artifact that names `v2/`, `cabal-v2.project`, its freeze file, or `eselsohr-v2` changes with the move.
This includes the remaining `development-workflow` requirements for the version command, pinned resolution, formatting and linting, and editor integration, the verification vocabulary in `openspec/config.yaml`, `AGENTS.md`, and the README.
The delta spec rewrites only the package requirement until the cutover starts.
A MODIFIED requirement replaces the whole requirement when it is archived, so the other blocks are written from the main spec as it stands then, after earlier changes such as `add-native-ci` and once the executable name is accepted.
Keep the README's concise, understated prose, not its stale assertions.

### Executable name

Verification uses `cabal run eselsohr` from the repository root, subject to the accepted executable name.
The specs, documentation, and later deployment name the executable, so the move uses the accepted name in all of them.

## Risks / Trade-offs

- [Concurrent branches change paths during the move] → Avoid parallel branches during cutover and land the move first.
- [A removed file still has a consumer] → Delete only code whose ownership and lack of consumers are clear; Build, Test, Quality, and HLS run after each step.
- [Pruned workflows leave the replacement unchecked] → Keep or replace the checks the replacement needs before removing legacy jobs.
- [Stale v2 paths survive in specs or documentation] → Search for `v2/`, `cabal-v2.project`, and `eselsohr-v2` as part of the documentation step.

## Open Questions

- The accepted executable and package names.
- Whether the author prefers another name for the tag than `eselsohr-1`.
