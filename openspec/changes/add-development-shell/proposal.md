# Proposal

## Why

Nix builds Eselsohr with the pinned dependencies, but a contributor who has it still needs GHCup, `cabal update`, and a second build of these dependencies.

## What Changes

- Add a development shell to the flake, in which the documented Cabal commands find every dependency already built.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `nix-packaging`: what `nix develop` offers to contributors.

## Non-goals

- Requiring this shell, or Nix at all.
- direnv, editor settings, and the tools for screenshots.

## Dependencies and approval gates

The shell waits until nixpkgs contains the final GHC 9.12.5, as explained in [design.md](design.md).
No approval gate is open.

## Impact

- `flake.nix`, new files in `nix/`, the workflow `nix`, and the README.
