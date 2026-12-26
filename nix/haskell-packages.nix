# The Haskell packages that Eselsohr needs, with the versions and flags that Cabal uses, and Eselsohr itself.
{ pkgs }:
let
  inherit (pkgs.lib) fileset;
  hackage = (import ./hackage.nix).packages;
in
pkgs.haskell.packages.ghc912.override {
  overrides =
    self: super:
    builtins.mapAttrs (_: expression: self.callPackage expression { }) hackage
    // {
      # In the expression of this package, zlib means the C library.
      zlib = self.callPackage hackage.zlib { inherit (pkgs) zlib; };

      mkDerivation = args: super.mkDerivation ({ enableLibraryProfiling = false; } // args);

      eselsohr-v2 = pkgs.haskell.lib.overrideCabal (self.callPackage ./eselsohr-v2.nix { }) {
        # The web tests listen on the loopback interface, which the sandbox of macOS forbids otherwise.
        __darwinAllowLocalNetworking = true;

        # A change of the files for operators doesn’t need another build.
        src = fileset.toSource {
          root = ../v2;
          fileset = fileset.difference ../v2 (
            fileset.unions [
              ../v2/OPERATING.md
              ../v2/contrib
            ]
          );
        };
      };
    };
}
