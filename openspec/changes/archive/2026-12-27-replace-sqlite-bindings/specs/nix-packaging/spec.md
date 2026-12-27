## MODIFIED Requirements

### Requirement: Same dependencies as Cabal
The flake SHALL build Eselsohr with the versions and flags in `cabal.project.freeze`, from the unpatched sources on Hackage, and with the version bounds of every package.
GHC, the packages that come with it, and the C libraries, such as SQLite, come from nixpkgs instead, and the comparison with the Haskell advisories doesn’t cover them.
The checks of the flake MUST fail if a version or flag differs, or if `cabal.project` contains a setting that Nix would ignore.

#### Scenario: A pin changes without its Nix expression
- **WHEN** the freeze file names another version or flag of a dependency than the flake uses
- **THEN** the checks of the flake fail and name the package and the difference

#### Scenario: The manifest changes without its Nix expression
- **WHEN** `eselsohr.cabal` gains or loses a dependency and `nix/eselsohr.nix` stays the same
- **THEN** the checks of the flake fail
