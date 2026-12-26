# Linters for the Nix files

Should statix and deadnix check our Nix files?

- Yes: a workflow fails if statix finds an antipattern or deadnix finds unused code.
- No: only nixfmt checks them, as before.

Assumption: yes.
They notice unused code and needless repetition, which nixfmt keeps.
Both come from the pinned nixpkgs, so there is no version to maintain, and `gate` doesn’t wait for them.
An update of nixpkgs can bring new rules, which then need a fix in the same pull request.

Changing it later costs the deletion of `nix/check-lints.nix` and of its line in `flake.nix`.

Relied on by: the requirement “Checked Nix files” in the [nix-packaging spec](../specs/nix-packaging/spec.md).
