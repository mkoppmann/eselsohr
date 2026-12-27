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

      # A package on Hackage has this name too, but Eselsohr needs the C library.
      inherit (pkgs) sqlite;

      mkDerivation = args: super.mkDerivation ({ enableLibraryProfiling = false; } // args);

      eselsohr = pkgs.haskell.lib.overrideCabal (self.callPackage ./eselsohr.nix { }) {
        # Some tests listen on the loopback interface, which the sandbox of macOS forbids otherwise.
        __darwinAllowLocalNetworking = true;

        # A change of any other file doesn’t need another build.
        src = fileset.toSource {
          root = ../.;
          fileset = fileset.unions [
            ../LICENSE
            ../app
            ../eselsohr.cabal
            ../fetch
            ../persistence
            ../runtime
            ../sqlite
            ../src
            ../test
            ../test-app
            ../test-fetch
            ../test-sqlite
            ../test-support
            ../test-web
            ../web
          ];
        };
      };
    };
}
