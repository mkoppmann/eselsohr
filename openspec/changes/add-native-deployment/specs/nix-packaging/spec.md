## MODIFIED Requirements

### Requirement: Nix workflow outside of the gate
A workflow SHALL build the checks of the flake on x86-64 Linux, ARM Linux, and Apple Silicon macOS every night, on demand, and for a pull request or a push to the default branch that changes the Nix files, the pins, the manifest, the executable, the code that fetches titles, or the files for systemd and proxies.
On Linux, it also runs the container image and the service without NixOS.
`gate` does not wait for it.
It keeps dependencies only in the cache of the workflows, and publishes nothing.

#### Scenario: A pull request changes only Haskell code
- **WHEN** a pull request changes modules in `v2/` that neither belong to the executable nor fetch titles, and neither the manifest nor the pins
- **THEN** the Nix workflow doesn’t run for it

#### Scenario: Run with unchanged inputs
- **WHEN** a run follows another one with the same Nix files and pins
- **THEN** it builds and tests Eselsohr itself, but none of its dependencies
