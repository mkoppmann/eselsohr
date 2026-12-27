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
  os-string,
  process,
  ram,
  sqlite,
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
  pname = "eselsohr";
  version = "2.0.0";
  src = ../.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    base
    base64-bytestring
    bluefin
    bytestring
    case-insensitive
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
    os-string
    sqlite-simple
    tasty
    tasty-hunit
    text
    time
    time-hourglass
    tls
    unix
    uuid-types
    wai
    warp
  ];
  librarySystemDepends = [ sqlite ];
  executableHaskellDepends = [
    base
    bytestring
    crypton
    crypton-x509-store
    crypton-x509-system
    directory
    filepath
    os-string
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
  description = "Self-hostable bookmark manager without user accounts";
  license = lib.meta.getLicenseFromSpdxId "EUPL-1.2";
  mainProgram = "eselsohr";
}
