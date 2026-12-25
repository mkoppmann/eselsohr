{
  mkDerivation,
  base,
  base64-bytestring,
  bluefin,
  bytestring,
  case-insensitive,
  containers,
  cryptohash-sha256,
  crypton,
  direct-sqlite,
  directory,
  filepath,
  http-types,
  idna2008,
  lib,
  lucid,
  network,
  network-uri,
  process,
  sqlite-simple,
  tasty,
  tasty-hunit,
  tasty-quickcheck,
  temporary,
  text,
  time,
  unix,
  uuid-types,
  wai,
  warp,
}:
mkDerivation {
  pname = "eselsohr-v2";
  version = "0.1.0.0";
  src = ../v2;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    base
    base64-bytestring
    bluefin
    bytestring
    containers
    cryptohash-sha256
    direct-sqlite
    directory
    filepath
    http-types
    idna2008
    lucid
    network-uri
    sqlite-simple
    tasty
    text
    time
    unix
    uuid-types
    wai
    warp
  ];
  executableHaskellDepends = [
    base
    bluefin
    crypton
    directory
    text
    time
    unix
  ];
  testHaskellDepends = [
    base
    base64-bytestring
    bluefin
    bytestring
    case-insensitive
    containers
    cryptohash-sha256
    crypton
    direct-sqlite
    directory
    filepath
    http-types
    network
    process
    sqlite-simple
    tasty
    tasty-hunit
    tasty-quickcheck
    temporary
    text
    time
    unix
    wai
    warp
  ];
  doHaddock = false;
  description = "Eselsohr 2 bookmark manager";
  license = lib.meta.getLicenseFromSpdxId "EUPL-1.2";
  mainProgram = "eselsohr-v2";
}
