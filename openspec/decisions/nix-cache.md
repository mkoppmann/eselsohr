# A public cache for Nix

Should there be a public binary cache with the built dependencies and Eselsohr itself?

- No: whoever installs Eselsohr with Nix compiles its 75 dependencies, which takes six minutes on four cores and repeats after an update of the pins or of nixpkgs. GHC and the C libraries come from the cache of NixOS.
- Yes: the author opens an account at a service such as Cachix and stores its token in the settings of the repository, and the nightly run uploads what it built. Each server that wants to use the cache has to trust its key.

Assumption: no, because it needs an account and a secret of the author, and publishes binaries.
The CI doesn’t need it, since it keeps the dependencies in the cache of GitHub Actions.

Changing it later costs one step in `nix.yml`, which runs only on `rewrite`, a sentence in the spec, and two lines in the configuration of each server, since NixOS doesn’t take a cache from an imported flake.

Relied on by: the change [add-nix-flake](../changes/add-nix-flake/proposal.md).
