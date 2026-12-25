# Nix in the gate

Should `gate` also require the Nix build?

- No: `gate` keeps building with Cabal. Nix has its own workflow, which runs every night and for pull requests that change the pins, the manifest, or the Nix files.
- Yes, in addition: every pull request also waits for the Nix build.
- Yes, instead: Nix replaces GHCup and Cabal in `gate`, and a nightly run checks that plain Cabal still works.

Assumption: no, because the CI shouldn’t become slow.
`gate` takes about two minutes.
With filled caches, a Nix run has to download GHC and then builds and tests for one minute, and after a change of the pins it takes six minutes more.
Both builds use the same versions and flags, so a change of the code rarely breaks only one of them.

Changing it later costs a job in `rewrite.yml`, and for the last option also a rewrite of `build.yml`.

Relied on by: the change [add-nix-flake](../changes/add-nix-flake/proposal.md).
