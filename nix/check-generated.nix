# Check that Nix builds Eselsohr with the same packages as Cabal, and that the generated files are up to date.
{ pkgs }:
let
  inherit (pkgs) lib;
  haskellPackages = import ./haskell-packages.nix { inherit pkgs; };
  generated = import ./hackage.nix;
  pins = import ./pins.nix {
    inherit lib;
    haskellPackages = pkgs.haskell.packages.ghc912;
  };

  problems =
    map (
      line: "This line of cabal.project is unknown to Nix or contradicts the freeze file: ${line}"
    ) pins.unknownSettings
    ++ lib.optional (
      generated.index-state != pins.index-state
    ) "nix/hackage.nix has another index state."
    ++ lib.concatLists (
      lib.mapAttrsToList (
        name:
        { flags, ... }:
        let
          pinned = map (flag: "-f${flag}") flags;
          built = lib.filter (lib.hasPrefix "-f") haskellPackages.${name}.configureFlags;
        in
        if !(generated.packages ? ${name}) then
          [ "${name} is missing in nix/hackage.nix." ]
        else
          lib.optional (
            lib.naturalSort built != lib.naturalSort pinned
          ) "${name} is built with the flags [${toString built}], but pinned with [${toString pinned}]."
      ) pins.packages
    );

  # cabal2nix needs a directory.
  manifest = lib.fileset.toSource {
    root = ../.;
    fileset = ../eselsohr.cabal;
  };

  # GHC with everything that Eselsohr and its tests depend on, directly or not.
  environment = haskellPackages.ghcWithPackages (
    _: haskellPackages.eselsohr.getBuildInputs.haskellBuildInputs
  );
in
pkgs.runCommand "eselsohr-generated-files"
  {
    nativeBuildInputs = [
      pkgs.cabal2nix-unwrapped
      pkgs.nixfmt
    ];
    problems = lib.concatLines problems;
    passthru = { inherit pins; };
  }
  ''
    installed() {
      # The names of internal libraries, which belong to a package, start with z-.
      "$1/bin/ghc-pkg" list --global --simple-output | tr ' ' '\n' | grep -v '^z-' | sort
    }
    installed ${haskellPackages.ghc} > ghc
    installed ${environment} > environment
    sed -n 's/.*any\.\([^ ]*\) ==\([0-9.]*\).*/\1-\2/p' ${../cabal.project.freeze} | sort > pinned

    # The versions of ghc-boot-th and ghc-internal contain the version of GHC, which nixpkgs decides about.
    for package in $(comm -13 environment pinned | grep -vE '^(ghc-boot-th|ghc-internal|hsc2hs)-'); do
      problems+="$package is pinned, but Nix has no package with this version."$'\n'
    done
    for package in $(comm -23 environment ghc | comm -23 - pinned); do
      problems+="$package isn’t pinned."$'\n'
    done

    cabal2nix --system x86_64-linux --src-expression ../. ${manifest} | nixfmt - > expected.nix
    diff ${./eselsohr.nix} expected.nix ||
      problems+="nix/eselsohr.nix doesn’t match eselsohr.cabal."$'\n'

    if [ -n "$problems" ]; then
      echo "$problems" >&2
      echo "Update the pins if necessary, and run scripts/update-nix.sh." >&2
      exit 1
    fi
    touch $out
  ''
