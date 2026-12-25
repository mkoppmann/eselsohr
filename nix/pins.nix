# What Cabal builds Eselsohr with, for scripts/update-nix.sh and for the check of the generated files.
{ lib, haskellPackages }:
let
  lines = file: lib.splitString "\n" (builtins.readFile file);
  project = lines ../cabal-v2.project;
  frozen = lines ../cabal-v2.project.freeze;

  # Return the name and the value of each line that the pattern matches.
  attributes =
    pattern: list:
    lib.listToAttrs (
      lib.concatMap (
        line:
        let
          match = builtins.match pattern line;
        in
        lib.optional (match != null) (lib.nameValuePair (lib.head match) (lib.last match))
      ) list
    );

  versions = attributes ".*any\\.([^ ]+) ==([0-9.]+),?" frozen;
  flags = attributes " *([^ .]+) ([+-][^,]+),?" frozen;

  # GHC brings some packages, for which nixpkgs contains null, and its own hsc2hs.
  fromHackage = lib.filterAttrs (
    name: _: name != "hsc2hs" && haskellPackages.${name} or true != null
  ) versions;

  # This index state wins over the one in cabal-v2.project.
  index-state = lib.concatStrings (
    lib.attrValues (attributes "(index-state): hackage\\.haskell\\.org (.*)" frozen)
  );
in
{
  inherit index-state;

  packages = lib.mapAttrs (name: version: {
    inherit version;
    flags = map (lib.removePrefix "+") (
      lib.filter (flag: flag != "") (lib.splitString " " (flags.${name} or ""))
    );
  }) fromHackage;

  # The freeze file repeats the flags of cabal-v2.project, but not its other settings.
  unknownSettings = lib.filter (
    line:
    line != ""
    && line != "index-state: ${index-state}"
    && builtins.match "--.*|packages: v2/eselsohr-v2\\.cabal|package .*|    flags: .*" line == null
  ) project;
}
