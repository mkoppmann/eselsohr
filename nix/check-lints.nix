# Check the handwritten Nix files with nixfmt, statix, and deadnix.
{ pkgs }:
let
  inherit (pkgs.lib) fileset;
  files = fileset.toSource {
    root = ../.;
    fileset = fileset.difference (fileset.fileFilter (file: file.hasExt "nix") ../.) (
      fileset.unions [
        ./eselsohr.nix
        ./hackage.nix
      ]
    );
  };
in
pkgs.runCommand "eselsohr-lints"
  {
    nativeBuildInputs = [
      pkgs.deadnix
      pkgs.nixfmt
      pkgs.statix
    ];
  }
  ''
    cd ${files}
    failed=
    find . -name '*.nix' -exec nixfmt --check {} + || failed=1
    statix check || failed=1
    deadnix --fail --hidden || failed=1
    [ -z "$failed" ]
    touch $out
  ''
