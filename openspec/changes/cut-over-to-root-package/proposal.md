# Proposal

## Why

Once [remove-version-1](../remove-version-1/proposal.md) has removed the other application, nothing justifies the directory `v2/`, a project file with its own name, and the option `--project-file` in every command.
This change covers milestone M10 and completes D1, which started Eselsohr 2 as an independent package.

## What Changes

- Move Eselsohr 2 from `v2/` to the root of the repository, so that `cabal build all` works there.
- **BREAKING**: call the package, the executable, and the container image `eselsohr` instead of `eselsohr-v2`, with the version 2.0.0.
- Let the scripts, workflows, and documentation work with any name of the default branch, so that the author can rename `rewrite` to `main` at any time.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `development-workflow`: the commands without `--project-file`, the new names and paths, and the default branch instead of `rewrite`.
- `nix-packaging`: the same.

## Non-goals

- Features, other pins, and other names of directories or modules.
- The prefix `v2.` of bearers, which names their format.
- A release. The version only becomes one when the author sets a tag.

## Dependencies and approval gates

The branch name depends on the first task of `remove-version-1`.
The move comes after `remove-version-1` and `add-native-deployment` are archived, because its new paths conflict with every other change.
The new name and version are the open decision [name-and-version](../../decisions/name-and-version.md).
The author merges the last pull request, and [does the rest](design.md#what-only-the-author-can-do) that agents can’t do.

## Impact

- Every file in `v2/`, `cabal-v2.project` with its freeze file, `hie.yaml`, the flake, `scripts/`, the workflows, and the documentation.
- Operators of a server with the executable or the container need the new name in their units and commands. Nobody is known to have one.
