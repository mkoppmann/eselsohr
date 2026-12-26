## MODIFIED Requirements

### Requirement: Package for three platforms
The flake SHALL offer the `eselsohr` executable as its default package for x86-64 Linux, ARM Linux, and Apple Silicon macOS.
It MUST be possible to evaluate the package for one platform on another without building anything.

#### Scenario: Run Eselsohr with Nix
- **WHEN** someone with Nix runs `nix run . -- --version` in the repository
- **THEN** the executable prints its version

#### Scenario: Evaluate the Linux package on a Mac
- **WHEN** the package for x86-64 Linux is evaluated on Apple Silicon macOS without a Linux builder
- **THEN** the evaluation succeeds

### Requirement: Same dependencies as Cabal
The flake SHALL build Eselsohr with the versions and flags in `cabal.project.freeze`, from the unpatched sources on Hackage, and with the version bounds of every package.
GHC, the packages that come with it, and the C libraries apart from the bundled SQLite come from nixpkgs instead, and the comparison with the Haskell advisories doesn’t cover them.
The checks of the flake MUST fail if a version or flag differs, or if `cabal.project` contains a setting that Nix would ignore.

#### Scenario: A pin changes without its Nix expression
- **WHEN** the freeze file names another version or flag of a dependency than the flake uses
- **THEN** the checks of the flake fail and name the package and the difference

#### Scenario: The manifest changes without its Nix expression
- **WHEN** `eselsohr.cabal` gains or loses a dependency and `nix/eselsohr.nix` stays the same
- **THEN** the checks of the flake fail

### Requirement: Nix workflow outside of the gate
A workflow SHALL build the checks of the flake on x86-64 Linux, ARM Linux, and Apple Silicon macOS every night, on demand, and for a pull request or a push to the default branch that changes the Nix files, the pins, the manifest, the executable, the code that fetches titles, or the files for systemd and proxies.
On Linux, it also runs the container image and the service without NixOS.
`gate` does not wait for it.
It keeps dependencies only in the cache of the workflows, and publishes nothing.

#### Scenario: A pull request changes only Haskell code
- **WHEN** a pull request changes modules that neither belong to the executable nor fetch titles, and neither the manifest nor the pins
- **THEN** the Nix workflow doesn’t run for it

#### Scenario: Run with unchanged inputs
- **WHEN** a run follows another one with the same Nix files and pins
- **THEN** it builds and tests Eselsohr itself, but none of its dependencies

### Requirement: Collections in a container
The image SHALL allow an operator to create a collection in the running container, with the settings and the volume of this container.
The owner URL MUST only appear on the standard output of this command, not in the log of the container.

#### Scenario: Create a collection in the running container
- **WHEN** the operator executes `eselsohr create-collection` in the running container
- **THEN** it prints an owner URL that the server opens at once, and the log of the container contains neither this URL nor its bearer
