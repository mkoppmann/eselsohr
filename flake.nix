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
          default = overrideCabal (justStaticExecutables haskellPackages.eselsohr) {
            # Warp knows where it is installed, and on macOS, the linker keeps this path although nothing uses it.
            # The package would then need Warp and GHC.
            postInstall = ''
              remove-references-to -t ${haskellPackages.warp} $out/bin/eselsohr
            '';
          };
        }
        // lib.optionalAttrs pkgs.stdenv.hostPlatform.isLinux {
          image = import ./nix/image.nix {
            inherit pkgs;
            package = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
          };
        }
      );

      nixosModules.default = lib.modules.importApply ./nix/module.nix { inherit self; };

      # Building the package also runs the tests of Eselsohr.
      # The module, its reverse proxies, and the fetching of titles are only tested on x86-64, because the ARM runners of GitHub can’t start virtual machines.
      checks = eachSystem (
        pkgs:
        {
          package = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
          generated = import ./nix/check-generated.nix { inherit pkgs; };
          lints = import ./nix/check-lints.nix { inherit pkgs; };
        }
        // lib.optionalAttrs (pkgs.stdenv.hostPlatform.system == "x86_64-linux") (
          let
            test =
              file: arguments:
              import file (
                {
                  inherit pkgs;
                  module = self.nixosModules.default;
                }
                // arguments
              );
          in
          {
            module = test ./nix/test-module.nix { };
            fetch = test ./nix/test-fetch.nix { };
            nginx = test ./nix/test-reverse-proxy.nix { proxy = "nginx"; };
            caddy = test ./nix/test-reverse-proxy.nix { proxy = "caddy"; };
            nginx-file = test ./nix/test-reverse-proxy.nix {
              proxy = "nginx";
              fromFile = true;
            };
            caddy-file = test ./nix/test-reverse-proxy.nix {
              proxy = "caddy";
              fromFile = true;
            };
          }
        )
      );

      formatter = eachSystem (pkgs: pkgs.nixfmt-tree);
    };
}
