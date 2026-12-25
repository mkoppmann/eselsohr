{
  description = "Eselsohr, a bookmark manager without user accounts";

  # The channel has the same content as the branch on GitHub, but can be reached without its API.
  inputs.nixpkgs.url = "https://channels.nixos.org/nixos-unstable/nixexprs.tar.xz";

  outputs =
    { self, nixpkgs }:
    let
      inherit (nixpkgs) lib;

      eachSystem =
        f:
        lib.genAttrs [ "x86_64-linux" "aarch64-linux" "aarch64-darwin" ] (
          system: f nixpkgs.legacyPackages.${system}
        );
    in
    {
      packages = eachSystem (
        pkgs:
        let
          inherit (pkgs.haskell.lib) justStaticExecutables overrideCabal;
          haskellPackages = import ./nix/haskell-packages.nix { inherit pkgs; };
        in
        {
          default = overrideCabal (justStaticExecutables haskellPackages.eselsohr-v2) {
            # Warp knows where it is installed, and on macOS, the linker keeps this path although nothing uses it.
            # The package would then need Warp and GHC.
            postInstall = ''
              remove-references-to -t ${haskellPackages.warp} $out/bin/eselsohr-v2
            '';
          };
        }
      );

      # Building the package also runs the tests of Eselsohr.
      checks = eachSystem (pkgs: {
        package = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
        generated = import ./nix/check-generated.nix { inherit pkgs; };
      });

      formatter = eachSystem (pkgs: pkgs.nixfmt-tree);
    };
}
