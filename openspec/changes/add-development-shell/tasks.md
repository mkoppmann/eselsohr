# Tasks

Both wait until [nixos-unstable](https://github.com/NixOS/nixpkgs/blob/nixos-unstable/pkgs/development/compilers/ghc/9.12.5.nix) has the version `9.12.5`, while a release candidate has 9.12.4 with a date.
They begin with `nix flake update`.

- [ ] 1.1 Add the development shell.
  - Goal: a contributor with Nix needs neither GHCup nor `cabal update`.
  - Scope: the shell in `flake.nix` with the tools of `scripts/versions.env`; a check that compares their versions with this file where they influence the result of `scripts/check.sh`; the README.
  - Settle first: OpenSpec, Markdownlint, and Cabal, whose versions in nixpkgs differ from this file; Fourmolu 0.20.1.0 has an attribute of its own there.
  - Checks: `scripts/check.sh quality` and `build`, and HLS, in `nix develop --ignore-environment` with an empty Cabal directory on x86-64 Linux; the shell for the other platforms at least in the workflow `nix`.
- [ ] 1.2 Follow the README in a fresh checkout with nothing but Nix, compare the result with the spec, and archive the change.
