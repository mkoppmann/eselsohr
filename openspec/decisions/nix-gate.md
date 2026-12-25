# Nix in the gate

Should `gate` also require the Nix build?

- No: `gate` keeps building with Cabal. Nix has its own workflow, which runs every night and for pull requests that change the pins, the manifest, the Nix files, or the code that fetches titles.
- Yes, in addition: every pull request also waits for the Nix build.
- Yes, instead: Nix replaces GHCup and Cabal in `gate`, and a nightly run checks that plain Cabal still works.

Assumption: no, because the CI shouldn’t become slow.
`gate` takes about two minutes.
With filled caches, a Nix run takes up to five minutes on Linux and six on macOS, and after a change of the pins or of nixpkgs seven and twelve.
Both builds use the same versions and flags, so a change of the code rarely breaks only one of them.

Changing it later costs a job in `rewrite.yml`, and for the last option also a rewrite of `build.yml`.

Relied on by: the change [add-nix-flake](../changes/add-nix-flake/proposal.md).
