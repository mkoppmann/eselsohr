{
  mkDerivation,
  async,
  base,
  base64-bytestring,
  bluefin,
  bytestring,
  case-insensitive,
  containers,
  cryptohash-sha256,
  crypton,
  crypton-x509,
  crypton-x509-store,
  crypton-x509-system,
  crypton-x509-validation,
  direct-sqlite,
  directory,
  filepath,
  http-client,
  http-types,
  idna2008,
  lib,
  lucid,
  network,
  network-uri,
  process,
  ram,
  sqlite-simple,
  tasty,
  tasty-hunit,
  tasty-quickcheck,
  temporary,
  text,
  time,
  time-hourglass,
  tls,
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
    crypton-x509-store
    crypton-x509-validation
    direct-sqlite
    directory
    filepath
    http-client
    http-types
    idna2008
    lucid
    network
    network-uri
    sqlite-simple
    tasty
    text
    time
    time-hourglass
    tls
    unix
    uuid-types
    wai
    warp
  ];
  executableHaskellDepends = [
    base
    bluefin
    bytestring
    crypton
    crypton-x509-store
    crypton-x509-system
    directory
    text
    time
    unix
  ];
  testHaskellDepends = [
    async
    base
    base64-bytestring
    bluefin
    bytestring
    case-insensitive
    containers
    cryptohash-sha256
    crypton
    crypton-x509
    crypton-x509-store
    direct-sqlite
    directory
    filepath
    http-client
    http-types
    network
    process
    ram
    sqlite-simple
    tasty
    tasty-hunit
    tasty-quickcheck
    temporary
    text
    time
    time-hourglass
    tls
    unix
    wai
    warp
  ];
  doHaddock = false;
  description = "Eselsohr 2 bookmark manager";
  license = lib.meta.getLicenseFromSpdxId "EUPL-1.2";
  mainProgram = "eselsohr-v2";
}
