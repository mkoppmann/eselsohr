# Proposal

## Why

Eselsohr 2 should be at home in Nix: one flake that builds, runs, tests, and deploys it, so that a NixOS server only has to import it.
The flake in the repository can’t do this, since it builds the legacy package from an old nixpkgs, ignores its version bounds, and allows broken packages.
Nix also ignores `cabal-v2.project`, so a flake that takes the packages of nixpkgs would ship something else than what the tests and the advisory check cover, currently a Warp with published advisories.

This change has no number among the milestones, because it depends on none of the features that are still missing.

## What Changes

- Replace the legacy flake with one that builds `eselsohr-v2` with the dependencies and flags of Cabal and runs its tests, on x86-64 and ARM Linux and on Apple Silicon macOS.
- Run this build in a workflow of its own, every night and for pull requests that change its inputs, while `gate` stays as fast as it is.
- Add a development shell in which the documented Cabal commands find every dependency already built.
- Add a NixOS module with the service, its private state, and a command that creates collections, tested in a virtual machine.
- Add a container image for Linux servers without NixOS, which contains the same package and is tested with Docker.
- **BREAKING**: remove `default.nix`, `shell.nix`, and the Nix build of the legacy package.

## Capabilities

### New Capabilities

- `nix-packaging`: what the flake offers, how its versions relate to those of Cabal, and what the NixOS module and the container image set up.

### Modified Capabilities

- `development-workflow`: the requirement about cache keys applies to the workflows that build with Cabal, since Nix keeps its dependencies under another key. Building, testing, and contributing with plain Cabal stays the same.

## Non-goals

- Requiring Nix, or replacing GHCup and Cabal in `gate`.
- A package in nixpkgs, a release, a public binary cache, or an image in a registry.
- A reverse proxy, TLS, backups, or the configuration of a particular server.
- Intel Macs, which nixpkgs no longer supports.
- Orchestration of containers, such as a file for Compose or Kubernetes, and the legacy `Dockerfile`, which stays until `cut-over-to-root-package`.

## Dependencies and approval gates

The package, the module, and the image only depend on the runnable replacement from `add-manual-bookmark-web`.
The development shell waits until nixpkgs contains the final GHC 9.12.5, as explained in `design.md`.
D4 applies: the flake uses the SQLite engine bundled with `direct-sqlite`.

The author wants Eselsohr 2 to be Nix-native without a slow CI.
What this means for `gate` and for a binary cache are the open decisions [nix-gate](../../decisions/nix-gate.md) and [nix-cache](../../decisions/nix-cache.md), and whether the image is published is [image-registry](../../decisions/image-registry.md).

## Impact

- `flake.nix`, `flake.lock`, and new files in `nix/`; `default.nix`, `shell.nix`, and the scripts in `bin/`, which need the legacy shell, disappear.
- A script that updates the generated files, and a workflow `nix.yml`.
- The list of paths in `rewrite.yml` that don’t start the legacy build.
- `add-native-deployment` loses its optional flake and container, and builds on the restrictions that the module has tested, and `cut-over-to-root-package` also moves the paths in the Nix files.
