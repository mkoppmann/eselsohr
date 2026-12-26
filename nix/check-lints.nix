# Check the Nix files that nobody generates with statix and deadnix.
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
      pkgs.statix
    ];
  }
  ''
    cd ${files}
    failed=
    statix check || failed=1
    deadnix --fail --hidden || failed=1
    [ -z "$failed" ]
    touch $out
  ''
