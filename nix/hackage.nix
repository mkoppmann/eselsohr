# Written by scripts/update-nix.sh.
{
  index-state = "2026-12-23T23:49:41Z";
  packages = {
    Only =
      {
        mkDerivation,
        base,
        deepseq,
        lib,
      }:
      mkDerivation {
        pname = "Only";
        version = "0.1";
        sha256 = "ab7aa193e8c257d3bda6b0b3c1cbcf74cdaa85ab08cb20c2dd62ba248c1ab265";
        revision = "2";
        editedCabalFile = "01rvhsm4gyvjpgakrj7nzlfb1bjhkkx87xj3hng2x00g3qc3s0y6";
        libraryHaskellDepends = [
          base
          deepseq
        ];
        doHaddock = false;
        doCheck = false;
        description = "The 1-tuple type or single-value \"collection\"";
        license = lib.licenses.bsd3;
      };
    QuickCheck =
      {
        mkDerivation,
        base,
        containers,
        deepseq,
        hint,
        lib,
        process,
        random,
        split,
        splitmix,
        template-haskell,
        transformers,
      }:
      mkDerivation {
        pname = "QuickCheck";
        version = "2.18.0.0";
        sha256 = "fd8462ad3b1c3bb90465ec581356cf5214673c1015d73f28f2e7a3df179bbc55";
        configureFlags = [
          "-f-old-random"
          "-ftemplatehaskell"
        ];
        libraryHaskellDepends = [
          base
          containers
          deepseq
          random
          splitmix
          template-haskell
          transformers
        ];
        testHaskellDepends = [
          base
          containers
          deepseq
          hint
          process
          split
          template-haskell
          transformers
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/nick8325/quickcheck";
        description = "Automatic testing of Haskell programs";
        license = lib.licenses.bsd3;
      };
    ansi-terminal =
      {
        mkDerivation,
        ansi-terminal-types,
        base,
        colour,
        lib,
      }:
      mkDerivation {
        pname = "ansi-terminal";
        version = "1.1.5";
        sha256 = "9cf083cef2e2ba88a425f132c8a82bfa931eb4b0c38232b2017f8fcea2e23073";
        configureFlags = [ "-f-example" ];
        isLibrary = true;
        isExecutable = true;
        libraryHaskellDepends = [
          ansi-terminal-types
          base
          colour
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/UnkindPartition/ansi-terminal";
        description = "Simple ANSI terminal support";
        license = lib.licenses.bsd3;
      };
    ansi-terminal-types =
      {
        mkDerivation,
        base,
        colour,
        lib,
      }:
      mkDerivation {
        pname = "ansi-terminal-types";
        version = "1.1.3";
        sha256 = "9fc9ce2157f1889bd99a4d22c9f1c64589590be0f797c3efe71c8fa17a11a689";
        libraryHaskellDepends = [
          base
          colour
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/UnkindPartition/ansi-terminal";
        description = "Types and functions used to represent SGR aspects";
        license = lib.licenses.bsd3;
      };
    appar =
      {
        mkDerivation,
        base,
        bytestring,
        lib,
      }:
      mkDerivation {
        pname = "appar";
        version = "0.1.8";
        sha256 = "c4ceeddc26525b58d82c41b6d3e32141371a200a6794aae185b6266ccc81631f";
        libraryHaskellDepends = [
          base
          bytestring
        ];
        doHaddock = false;
        doCheck = false;
        description = "A simple applicative parser";
        license = lib.licenses.bsd3;
      };
    async =
      {
        mkDerivation,
        base,
        hashable,
        HUnit,
        lib,
        stm,
        test-framework,
        test-framework-hunit,
        unordered-containers,
      }:
      mkDerivation {
        pname = "async";
        version = "2.2.6";
        sha256 = "148571bc188003101241da6c49131d07324e63a88ed283a84def2e9694599619";
        configureFlags = [
          "-f-bench"
          "-f-debug-auto-label"
        ];
        isLibrary = true;
        isExecutable = true;
        libraryHaskellDepends = [
          base
          hashable
          stm
          unordered-containers
        ];
        testHaskellDepends = [
          base
          HUnit
          stm
          test-framework
          test-framework-hunit
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/simonmar/async";
        description = "Run IO operations asynchronously and wait for their results";
        license = lib.licenses.bsd3;
      };
    attoparsec =
      {
        mkDerivation,
        array,
        base,
        bytestring,
        case-insensitive,
        containers,
        deepseq,
        directory,
        filepath,
        ghc-prim,
        http-types,
        lib,
        parsec,
        QuickCheck,
        quickcheck-unicode,
        scientific,
        tasty,
        tasty-bench,
        tasty-quickcheck,
        text,
        transformers,
        unordered-containers,
        vector,
      }:
      mkDerivation {
        pname = "attoparsec";
        version = "0.14.4";
        sha256 = "3f337fe58624565de12426f607c23e60c7b09c86b4e3adfc827ca188c9979e6c";
        revision = "6";
        editedCabalFile = "1wrm23wl373219znwbcgpdpyw6a9ahwwhbvx387h07vln459s4im";
        configureFlags = [ "-f-developer" ];
        libraryHaskellDepends = [
          array
          base
          bytestring
          containers
          deepseq
          ghc-prim
          scientific
          text
          transformers
        ];
        testHaskellDepends = [
          array
          base
          bytestring
          deepseq
          QuickCheck
          quickcheck-unicode
          scientific
          tasty
          tasty-quickcheck
          text
          transformers
          vector
        ];
        benchmarkHaskellDepends = [
          array
          base
          bytestring
          case-insensitive
          containers
          deepseq
          directory
          filepath
          ghc-prim
          http-types
          parsec
          scientific
          tasty-bench
          text
          transformers
          unordered-containers
          vector
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/haskell/attoparsec";
        description = "Fast combinator parsing for bytestrings and text";
        license = lib.licenses.bsd3;
      };
    auto-update =
      {
        mkDerivation,
        base,
        exceptions,
        hspec,
        hspec-discover,
        HUnit,
        lib,
        retry,
        stm,
      }:
      mkDerivation {
        pname = "auto-update";
        version = "0.2.7";
        sha256 = "bdc1cec3400e87801d2d9c961a857fbea1932d1f74cc3358dbae3cc9faf1f0fe";
        libraryHaskellDepends = [
          base
          stm
        ];
        testHaskellDepends = [
          base
          exceptions
          hspec
          HUnit
          retry
        ];
        testToolDepends = [ hspec-discover ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/yesodweb/wai";
        description = "Efficiently run periodic, on-demand actions";
        license = lib.licenses.mit;
      };
    base-orphans =
      {
        mkDerivation,
        base,
        hspec,
        hspec-discover,
        lib,
        QuickCheck,
      }:
      mkDerivation {
        pname = "base-orphans";
        version = "0.9.4";
        sha256 = "08cc283a31350f7bd28b2a5d31af693ee337f2593d3e7222999b72dd4954c72b";
        libraryHaskellDepends = [ base ];
        testHaskellDepends = [
          base
          hspec
          QuickCheck
        ];
        testToolDepends = [ hspec-discover ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/haskell-compat/base-orphans#readme";
        description = "Backwards-compatible orphan instances for base";
        license = lib.licenses.mit;
      };
    base16 =
      {
        mkDerivation,
        base,
        base16-bytestring,
        bytestring,
        criterion,
        deepseq,
        lib,
        primitive,
        QuickCheck,
        random-bytestring,
        tasty,
        tasty-hunit,
        tasty-quickcheck,
        text,
        text-short,
      }:
      mkDerivation {
        pname = "base16";
        version = "1.0";
        sha256 = "86366364910b78609677817cf3f987bf1690e1f75bba04bc91a5ed993d619cde";
        revision = "4";
        editedCabalFile = "0xvk439dhk1znz3zc0127rqs09p7bqbp5pal77hcvwk8h4i43lsd";
        libraryHaskellDepends = [
          base
          bytestring
          deepseq
          primitive
          text
          text-short
        ];
        testHaskellDepends = [
          base
          base16-bytestring
          bytestring
          QuickCheck
          random-bytestring
          tasty
          tasty-hunit
          tasty-quickcheck
          text
          text-short
        ];
        benchmarkHaskellDepends = [
          base
          base16-bytestring
          bytestring
          criterion
          deepseq
          random-bytestring
          text
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/emilypi/base16";
        description = "Fast RFC 4648-compliant Base16 encoding";
        license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
      };
    base16-bytestring =
      {
        mkDerivation,
        base,
        bytestring,
        criterion,
        deepseq,
        HUnit,
        lib,
        QuickCheck,
        test-framework,
        test-framework-hunit,
        test-framework-quickcheck2,
      }:
      mkDerivation {
        pname = "base16-bytestring";
        version = "1.0.2.0";
        sha256 = "1d5a91143ef0e22157536093ec8e59d226a68220ec89378d5dcaeea86472c784";
        revision = "1";
        editedCabalFile = "1zg2c9jwpbmwnpfw5ail1bvnhasrx8zks8rzn3q7kz69ks7yi556";
        libraryHaskellDepends = [
          base
          bytestring
        ];
        testHaskellDepends = [
          base
          bytestring
          HUnit
          QuickCheck
          test-framework
          test-framework-hunit
          test-framework-quickcheck2
        ];
        benchmarkHaskellDepends = [
          base
          bytestring
          criterion
          deepseq
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://github.com/haskell/base16-bytestring";
        description = "RFC 4648-compliant Base16 encodings for ByteStrings";
        license = lib.licenses.bsd3;
      };
    base64 =
      {
        mkDerivation,
        base,
        base64-bytestring,
        bytestring,
        criterion,
        deepseq,
        lib,
        QuickCheck,
        random-bytestring,
        tasty,
        tasty-hunit,
        tasty-quickcheck,
        text,
        text-short,
      }:
      mkDerivation {
        pname = "base64";
        version = "2.1";
        sha256 = "9cf10b04af874d25a15535ca9ae0cb380241ddd3bf42e035f355c50a016bfe9c";
        configureFlags = [ "-f-simd" ];
        libraryHaskellDepends = [
          base
          bytestring
          deepseq
          text
          text-short
        ];
        testHaskellDepends = [
          base
          base64-bytestring
          bytestring
          QuickCheck
          random-bytestring
          tasty
          tasty-hunit
          tasty-quickcheck
          text
          text-short
        ];
        benchmarkHaskellDepends = [
          base
          base64-bytestring
          bytestring
          criterion
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/emilypi/base64";
        description = "A modern Base64 library";
        license = lib.licenses.bsd3;
      };
    base64-bytestring =
      {
        mkDerivation,
        base,
        bytestring,
        criterion,
        deepseq,
        HUnit,
        lib,
        QuickCheck,
        test-framework,
        test-framework-hunit,
        test-framework-quickcheck2,
      }:
      mkDerivation {
        pname = "base64-bytestring";
        version = "1.2.1.0";
        sha256 = "fbf8ed30edde271eb605352021431d8f1b055f95a56af31fe2eacf6bdfdc49c9";
        revision = "1";
        editedCabalFile = "00wqskhc31agyxvm7546367qb33v5i3j31sibcw6vihli77mqc25";
        libraryHaskellDepends = [
          base
          bytestring
        ];
        testHaskellDepends = [
          base
          bytestring
          HUnit
          QuickCheck
          test-framework
          test-framework-hunit
          test-framework-quickcheck2
        ];
        benchmarkHaskellDepends = [
          base
          bytestring
          criterion
          deepseq
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/haskell/base64-bytestring";
        description = "Fast base64 encoding and decoding for ByteStrings";
        license = lib.licenses.bsd3;
      };
    blaze-builder =
      {
        mkDerivation,
        base,
        bytestring,
        HUnit,
        lib,
        QuickCheck,
        test-framework,
        test-framework-hunit,
        test-framework-quickcheck2,
        text,
        utf8-string,
      }:
      mkDerivation {
        pname = "blaze-builder";
        version = "0.4.4.1";
        sha256 = "971d360428ac97af9a4e55e4f2c23649f6cedc0ce5d6e94d520e663f33ea5113";
        libraryHaskellDepends = [
          base
          bytestring
          text
        ];
        testHaskellDepends = [
          base
          bytestring
          HUnit
          QuickCheck
          test-framework
          test-framework-hunit
          test-framework-quickcheck2
          text
          utf8-string
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/blaze-builder/blaze-builder";
        description = "Efficient buffered output";
        license = lib.licenses.bsd3;
      };
    blaze-textual =
      {
        mkDerivation,
        base,
        blaze-builder,
        bytestring,
        double-conversion,
        ghc-prim,
        integer-gmp,
        lib,
        old-locale,
        QuickCheck,
        test-framework,
        test-framework-quickcheck2,
        text,
        vector,
      }:
      mkDerivation {
        pname = "blaze-textual";
        version = "0.2.3.1";
        sha256 = "dd2acac978433e4001302190e530829707203febbc664966c3d347ecac5717b2";
        configureFlags = [
          "-f-developer"
          "-f-integer-simple"
          "-fnative"
        ];
        libraryHaskellDepends = [
          base
          blaze-builder
          bytestring
          ghc-prim
          integer-gmp
          old-locale
          text
          vector
        ];
        testHaskellDepends = [
          base
          blaze-builder
          bytestring
          double-conversion
          QuickCheck
          test-framework
          test-framework-quickcheck2
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://github.com/swamp-agr/blaze-textual";
        description = "Fast rendering of common datatypes";
        license = lib.licenses.bsd3;
      };
    bluefin =
      {
        mkDerivation,
        bluefin-internal,
        lib,
      }:
      mkDerivation {
        pname = "bluefin";
        version = "0.10.1.0";
        sha256 = "d3d235146fccaa10ade599333cf681e6601be80467f415461d01b09657c46d14";
        libraryHaskellDepends = [ bluefin-internal ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/tomjaguarpaw/bluefin";
        description = "The Bluefin effect system";
        license = lib.meta.getLicenseFromSpdxId "MIT";
      };
    bluefin-internal =
      {
        mkDerivation,
        async,
        base,
        lib,
        monad-control,
        primitive,
        transformers,
        transformers-base,
        unliftio-core,
        vault,
      }:
      mkDerivation {
        pname = "bluefin-internal";
        version = "0.11.0.0";
        sha256 = "33215ba238d16e0681050d9cb0f43543298e187cd76af4fad36bf534bd950161";
        libraryHaskellDepends = [
          async
          base
          monad-control
          primitive
          transformers
          transformers-base
          unliftio-core
          vault
        ];
        testHaskellDepends = [
          async
          base
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/tomjaguarpaw/bluefin";
        description = "The Bluefin effect system, internals";
        license = lib.meta.getLicenseFromSpdxId "MIT";
      };
    bsb-http-chunked =
      {
        mkDerivation,
        attoparsec,
        base,
        blaze-builder,
        bytestring,
        deepseq,
        doctest,
        gauge,
        hedgehog,
        lib,
        semigroups,
        tasty,
        tasty-hedgehog,
        tasty-hunit,
      }:
      mkDerivation {
        pname = "bsb-http-chunked";
        version = "0.0.0.4";
        sha256 = "148309e23eb8b261c1de374712372d62d8c8dc8ee504c392809c7ec33c0a0e7c";
        revision = "4";
        editedCabalFile = "0fx431lgf3mhlg4fg9yqs49c43pwrypf4mdi7vx3q78vqdqp7khw";
        libraryHaskellDepends = [
          base
          bytestring
        ];
        testHaskellDepends = [
          attoparsec
          base
          blaze-builder
          bytestring
          doctest
          hedgehog
          tasty
          tasty-hedgehog
          tasty-hunit
        ];
        benchmarkHaskellDepends = [
          base
          blaze-builder
          bytestring
          deepseq
          gauge
          semigroups
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://github.com/sjakobi/bsb-http-chunked";
        description = "Chunked HTTP transfer encoding for bytestring builders";
        license = lib.licenses.bsd3;
      };
    byteorder =
      {
        mkDerivation,
        base,
        lib,
      }:
      mkDerivation {
        pname = "byteorder";
        version = "1.0.4";
        sha256 = "bd20bbb586947f99c38a4c93d9d0266f49f6fc581767b51ba568f6d5d52d2919";
        libraryHaskellDepends = [ base ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://community.haskell.org/~aslatter/code/byteorder";
        description = "Exposes the native endianness or byte ordering of the system";
        license = lib.licenses.bsd3;
      };
    call-stack =
      {
        mkDerivation,
        base,
        filepath,
        lib,
        nanospec,
      }:
      mkDerivation {
        pname = "call-stack";
        version = "0.4.0";
        sha256 = "430bcf8a3404f7e55319573c0b807b1356946f0c8f289bb3d9afb279c636b87b";
        libraryHaskellDepends = [ base ];
        testHaskellDepends = [
          base
          filepath
          nanospec
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/sol/call-stack#readme";
        description = "Use GHC call-stacks in a backward compatible way";
        license = lib.licenses.mit;
      };
    case-insensitive =
      {
        mkDerivation,
        base,
        bytestring,
        criterion,
        deepseq,
        hashable,
        HUnit,
        lib,
        test-framework,
        test-framework-hunit,
        text,
      }:
      mkDerivation {
        pname = "case-insensitive";
        version = "1.2.1.0";
        sha256 = "296dc17e0c5f3dfb3d82ced83e4c9c44c338ecde749b278b6eae512f1d04e406";
        libraryHaskellDepends = [
          base
          bytestring
          deepseq
          hashable
          text
        ];
        testHaskellDepends = [
          base
          bytestring
          HUnit
          test-framework
          test-framework-hunit
          text
        ];
        benchmarkHaskellDepends = [
          base
          bytestring
          criterion
          deepseq
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/basvandijk/case-insensitive";
        description = "Case insensitive string comparison";
        license = lib.licenses.bsd3;
      };
    cereal =
      {
        mkDerivation,
        array,
        base,
        bytestring,
        containers,
        ghc-prim,
        lib,
        QuickCheck,
        test-framework,
        test-framework-quickcheck2,
      }:
      mkDerivation {
        pname = "cereal";
        version = "0.5.8.3";
        sha256 = "99905220661b26e5bd91130bd9772554938608a5b1d717240a6eb331121e0f6a";
        configureFlags = [ "-f-bytestring-builder" ];
        libraryHaskellDepends = [
          array
          base
          bytestring
          containers
          ghc-prim
        ];
        testHaskellDepends = [
          base
          bytestring
          QuickCheck
          test-framework
          test-framework-quickcheck2
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/GaloisInc/cereal";
        description = "A binary serialization library";
        license = lib.licenses.bsd3;
      };
    colour =
      {
        mkDerivation,
        base,
        HUnit,
        lib,
        QuickCheck,
        random,
        test-framework,
        test-framework-hunit,
        test-framework-quickcheck2,
      }:
      mkDerivation {
        pname = "colour";
        version = "2.3.7";
        sha256 = "1f3b1055675abe4e3362800cc9bf7ab9b92dfdf21a1f6c82b252611270be9680";
        enableSeparateDataOutput = true;
        libraryHaskellDepends = [ base ];
        testHaskellDepends = [
          base
          HUnit
          QuickCheck
          random
          test-framework
          test-framework-hunit
          test-framework-quickcheck2
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://www.haskell.org/haskellwiki/Colour";
        description = "A model for human colour/color perception";
        license = lib.licenses.mit;
      };
    cookie =
      {
        mkDerivation,
        base,
        bytestring,
        data-default-class,
        deepseq,
        HUnit,
        lib,
        QuickCheck,
        tasty,
        tasty-hunit,
        tasty-quickcheck,
        text,
        time,
      }:
      mkDerivation {
        pname = "cookie";
        version = "0.5.1";
        sha256 = "1adde62726e3a3bbe147c02514fe0c4f5f2c5a2ff63842deac10c451a2a6f7a0";
        libraryHaskellDepends = [
          base
          bytestring
          data-default-class
          deepseq
          text
          time
        ];
        testHaskellDepends = [
          base
          bytestring
          HUnit
          QuickCheck
          tasty
          tasty-hunit
          tasty-quickcheck
          text
          time
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/snoyberg/cookie";
        description = "HTTP cookie parsing and rendering";
        license = lib.licenses.mit;
      };
    cryptohash-sha256 =
      {
        mkDerivation,
        base,
        base16-bytestring,
        bytestring,
        criterion,
        lib,
        SHA,
        tasty,
        tasty-hunit,
        tasty-quickcheck,
      }:
      mkDerivation {
        pname = "cryptohash-sha256";
        version = "0.11.102.1";
        sha256 = "73a7dc7163871a80837495039a099967b11f5c4fe70a118277842f7a713c6bf6";
        revision = "6";
        editedCabalFile = "01s12sl5mxvraj5fj3cs0pkb03pm8xpjz13y09dpl7i6rv6f578f";
        configureFlags = [
          "-f-exe"
          "-fuse-cbits"
        ];
        isLibrary = true;
        isExecutable = true;
        libraryHaskellDepends = [
          base
          bytestring
        ];
        testHaskellDepends = [
          base
          base16-bytestring
          bytestring
          SHA
          tasty
          tasty-hunit
          tasty-quickcheck
        ];
        benchmarkHaskellDepends = [
          base
          bytestring
          criterion
          SHA
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/haskell-hvr/cryptohash-sha256";
        description = "Fast, pure and practical SHA-256 implementation";
        license = lib.licenses.bsd3;
      };
    crypton =
      {
        mkDerivation,
        base,
        base16,
        bytestring,
        deepseq,
        hspec,
        hspec-discover,
        integer-gmp,
        lib,
        primitive,
        QuickCheck,
        ram,
        random,
        tasty-bench,
        text,
        unix,
      }:
      mkDerivation {
        pname = "crypton";
        version = "2.3.6";
        sha256 = "ff09f77a11f69c766be26c76d285f9ddd1069c3a899589e03a9fbc60497f551a";
        configureFlags = [
          "-f-check_alignment"
          "-finteger-gmp"
          "-f-old_toolchain_inliner"
          "-fsupport_aesni"
          "-fsupport_deepseq"
          "-fsupport_pclmuldq"
          "-fsupport_s2n_bignum"
          "-f-support_sse"
          "-fuse_target_attributes"
        ];
        libraryHaskellDepends = [
          base
          base16
          bytestring
          deepseq
          integer-gmp
          primitive
          ram
          text
        ];
        testHaskellDepends = [
          base
          bytestring
          hspec
          QuickCheck
          ram
          unix
        ];
        testToolDepends = [ hspec-discover ];
        benchmarkHaskellDepends = [
          base
          bytestring
          deepseq
          ram
          random
          tasty-bench
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/kazu-yamamoto/crypton";
        description = "Cryptography Primitives";
        license = "BSD-3-Clause AND MIT AND ISC";
      };
    crypton-asn1-encoding =
      {
        mkDerivation,
        base,
        bytestring,
        crypton-asn1-types,
        lib,
        tasty,
        tasty-quickcheck,
        time-hourglass,
      }:
      mkDerivation {
        pname = "crypton-asn1-encoding";
        version = "0.11.0";
        sha256 = "e44d8e0bdf7a0b925c006ad38a7f6d4a3f9439c7b31e425d4de46af04c400b76";
        libraryHaskellDepends = [
          base
          bytestring
          crypton-asn1-types
          time-hourglass
        ];
        testHaskellDepends = [
          base
          bytestring
          crypton-asn1-types
          tasty
          tasty-quickcheck
          time-hourglass
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/mpilgrem/crypton-asn1";
        description = "ASN.1 data (raw, BER or DER) readers and writers";
        license = lib.licenses.bsd3;
      };
    crypton-asn1-parse =
      {
        mkDerivation,
        base,
        bytestring,
        crypton-asn1-types,
        lib,
      }:
      mkDerivation {
        pname = "crypton-asn1-parse";
        version = "0.10.0";
        sha256 = "35c0f278d8fcb720b4ad89c2a7f256f7fb098b9f71a0aeb493a4c3c0fe7728d9";
        libraryHaskellDepends = [
          base
          bytestring
          crypton-asn1-types
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/mpilgrem/crypton-asn1";
        description = "A monadic parser combinator for a ASN.1 stream.";
        license = lib.licenses.bsd3;
      };
    crypton-asn1-types =
      {
        mkDerivation,
        base,
        base16,
        bytestring,
        lib,
        time-hourglass,
      }:
      mkDerivation {
        pname = "crypton-asn1-types";
        version = "0.4.1";
        sha256 = "61efc63877a0d3ddb992a793839d9427c1597e095a6e1f63c04e05fd3e4e302d";
        libraryHaskellDepends = [
          base
          base16
          bytestring
          time-hourglass
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://github.com/mpilgrem/crypton-asn1";
        description = "ASN.1 types";
        license = lib.licenses.bsd3;
      };
    crypton-pem =
      {
        mkDerivation,
        base,
        base64,
        bytestring,
        deepseq,
        HUnit,
        lib,
        QuickCheck,
        test-framework,
        test-framework-hunit,
        test-framework-quickcheck2,
        text,
      }:
      mkDerivation {
        pname = "crypton-pem";
        version = "0.3.0";
        sha256 = "1fadab8cba74c6acd74873f06415b4a2a7c84b16b43425217a7beb0ec5830540";
        libraryHaskellDepends = [
          base
          base64
          bytestring
          deepseq
          text
        ];
        testHaskellDepends = [
          base
          bytestring
          HUnit
          QuickCheck
          test-framework
          test-framework-hunit
          test-framework-quickcheck2
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://github.com/mpilgrem/crypton-pem";
        description = "Privacy Enhanced Mail (PEM) file format reader and writer";
        license = lib.licenses.bsd3;
      };
    crypton-x509 =
      {
        mkDerivation,
        base,
        bytestring,
        containers,
        crypton,
        crypton-asn1-encoding,
        crypton-asn1-parse,
        crypton-asn1-types,
        crypton-pem,
        lib,
        mtl,
        ram,
        tasty,
        tasty-quickcheck,
        time-hourglass,
        transformers,
      }:
      mkDerivation {
        pname = "crypton-x509";
        version = "1.11.1";
        sha256 = "e30654bf9858f2090269d87c0a18b76eadc781facaeb60912402d529fd468588";
        libraryHaskellDepends = [
          base
          bytestring
          containers
          crypton
          crypton-asn1-encoding
          crypton-asn1-parse
          crypton-asn1-types
          crypton-pem
          ram
          time-hourglass
          transformers
        ];
        testHaskellDepends = [
          base
          bytestring
          crypton
          crypton-asn1-encoding
          crypton-asn1-types
          mtl
          ram
          tasty
          tasty-quickcheck
          time-hourglass
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/kazu-yamamoto/crypton-certificate";
        description = "X509 reader and writer";
        license = lib.licenses.bsd3;
      };
    crypton-x509-store =
      {
        mkDerivation,
        base,
        bytestring,
        containers,
        crypton,
        crypton-asn1-encoding,
        crypton-asn1-types,
        crypton-pem,
        crypton-x509,
        directory,
        filepath,
        lib,
        mtl,
        tasty,
        tasty-hunit,
        unix,
      }:
      mkDerivation {
        pname = "crypton-x509-store";
        version = "1.10.2";
        sha256 = "7d1cb8faf003361cbf654fcba9921b5de493d0c3e113948486359964036db6c9";
        revision = "1";
        editedCabalFile = "0icz6dqcilsamp5sdvlx2wlnksnmlj5hx6ynarys62mkyvjkdi8v";
        libraryHaskellDepends = [
          base
          bytestring
          containers
          crypton
          crypton-asn1-encoding
          crypton-asn1-types
          crypton-pem
          crypton-x509
          directory
          filepath
          mtl
          unix
        ];
        testHaskellDepends = [
          base
          bytestring
          crypton-asn1-types
          crypton-x509
          directory
          filepath
          tasty
          tasty-hunit
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/kazu-yamamoto/crypton-certificate";
        description = "X.509 collection accessing and storing methods";
        license = lib.licenses.bsd3;
      };
    crypton-x509-system =
      {
        mkDerivation,
        base,
        bytestring,
        containers,
        crypton-x509,
        crypton-x509-store,
        directory,
        filepath,
        lib,
        mtl,
      }:
      mkDerivation {
        pname = "crypton-x509-system";
        version = "1.10.2";
        sha256 = "88fd2240c4f07cbfd4bc64dbb475a43c17f4555114ac4007852b246b73b7149e";
        libraryHaskellDepends = [
          base
          bytestring
          containers
          crypton-x509
          crypton-x509-store
          directory
          filepath
          mtl
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/kazu-yamamoto/crypton-certificate";
        description = "Handle per-operating-system X.509 accessors and storage";
        license = lib.licenses.bsd3;
      };
    crypton-x509-validation =
      {
        mkDerivation,
        base,
        bytestring,
        containers,
        crypton,
        crypton-asn1-encoding,
        crypton-asn1-types,
        crypton-pem,
        crypton-x509,
        crypton-x509-store,
        data-default,
        iproute,
        lib,
        mtl,
        ram,
        tasty,
        tasty-hunit,
        time-hourglass,
      }:
      mkDerivation {
        pname = "crypton-x509-validation";
        version = "1.11.0";
        sha256 = "9fa3ab0204c4743fc4c5a2a20d172783d9717451db5f1488b2d0aaa6f230e292";
        revision = "1";
        editedCabalFile = "1sc3b6s1q8jc3rw1dnn6kn9wh6g08imls83jbizqbny3fvabhsgn";
        libraryHaskellDepends = [
          base
          bytestring
          containers
          crypton
          crypton-asn1-encoding
          crypton-asn1-types
          crypton-pem
          crypton-x509
          crypton-x509-store
          data-default
          iproute
          mtl
          ram
          time-hourglass
        ];
        testHaskellDepends = [
          base
          bytestring
          crypton
          crypton-asn1-encoding
          crypton-asn1-types
          crypton-x509
          crypton-x509-store
          data-default
          ram
          tasty
          tasty-hunit
          time-hourglass
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/kazu-yamamoto/crypton-certificate";
        description = "X.509 Certificate and CRL validation";
        license = lib.licenses.bsd3;
      };
    data-default =
      {
        mkDerivation,
        base,
        containers,
        lib,
        mtl,
      }:
      mkDerivation {
        pname = "data-default";
        version = "0.8.0.2";
        sha256 = "fa7d5de70ccef7381a7f17cd64948de1c24b620de13e1cd55c36c26949870799";
        libraryHaskellDepends = [
          base
          containers
        ];
        testHaskellDepends = [
          base
          containers
          mtl
        ];
        doHaddock = false;
        doCheck = false;
        description = "A class for types with a default value";
        license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
      };
    data-default-class =
      {
        mkDerivation,
        data-default,
        lib,
      }:
      mkDerivation {
        pname = "data-default-class";
        version = "0.2.0.0";
        sha256 = "0ae530c4fb0bd6c8a8ba399429ccd9c75f9c7696049117178f4ceeb2bd08d5b4";
        libraryHaskellDepends = [ data-default ];
        doHaddock = false;
        doCheck = false;
        description = "A class for types with a default value (compatibility shim)";
        license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
      };
    direct-sqlite =
      {
        mkDerivation,
        base,
        base16-bytestring,
        bytestring,
        directory,
        HUnit,
        lib,
        temporary,
        text,
      }:
      mkDerivation {
        pname = "direct-sqlite";
        version = "2.3.29";
        sha256 = "5f2ace38a7a926363fe72b1ad882764d68333bba88709c0f8f036d26c9b4d0af";
        configureFlags = [
          "-f-dbstat"
          "-f-fulltextsearch"
          "-fhaveusleep"
          "-fjson1"
          "-f-mathfunctions"
          "-f-systemlib"
          "-f-urifilenames"
        ];
        libraryHaskellDepends = [
          base
          bytestring
          text
        ];
        testHaskellDepends = [
          base
          base16-bytestring
          bytestring
          directory
          HUnit
          temporary
          text
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/IreneKnapp/direct-sqlite";
        description = "Low-level binding to SQLite3. Includes UTF8 and BLOB support.";
        license = lib.licenses.bsd3;
      };
    ech-config =
      {
        mkDerivation,
        base,
        base16-bytestring,
        bytestring,
        filepath,
        lib,
        network-byte-order,
      }:
      mkDerivation {
        pname = "ech-config";
        version = "0.0.2";
        sha256 = "3bc6c3ff4a640fe9873d9776553d90dce5db4ee844c31133ecd8fbbb09d5567b";
        configureFlags = [ "-f-devel" ];
        isLibrary = true;
        isExecutable = true;
        libraryHaskellDepends = [
          base
          base16-bytestring
          bytestring
          filepath
          network-byte-order
        ];
        doHaddock = false;
        doCheck = false;
        description = "Config for TLS Encrypted Client Hello";
        license = lib.licenses.bsd3;
      };
    hashable =
      {
        mkDerivation,
        base,
        bytestring,
        containers,
        deepseq,
        filepath,
        ghc-prim,
        lib,
        os-string,
        primitive,
        QuickCheck,
        tasty,
        tasty-hunit,
        tasty-quickcheck,
        text,
      }:
      mkDerivation {
        pname = "hashable";
        version = "1.5.1.0";
        sha256 = "ed0b7c10ce92c9ffe45420dadc38c6d39db486ff3633ff13567cc9f75f79b112";
        configureFlags = [
          "-f-arch-native"
          "-f-random-initial-seed"
        ];
        libraryHaskellDepends = [
          base
          bytestring
          containers
          deepseq
          filepath
          os-string
          text
        ];
        testHaskellDepends = [
          base
          bytestring
          filepath
          ghc-prim
          os-string
          primitive
          QuickCheck
          tasty
          tasty-hunit
          tasty-quickcheck
          text
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://github.com/haskell-unordered-containers/hashable";
        description = "A class for types that can be converted to a hash value";
        license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
      };
    hpke =
      {
        mkDerivation,
        base,
        base16-bytestring,
        bytestring,
        crypton,
        hspec,
        hspec-discover,
        lib,
        ram,
      }:
      mkDerivation {
        pname = "hpke";
        version = "0.4.0";
        sha256 = "b6368ec36e0923d53bd9b054df0ae15f0d5b9499e5c23eaa205f5cc0ae34f18f";
        revision = "1";
        editedCabalFile = "1rrqarzf6rb3jjyfh1fxfi2wy4pd2fyljzjkga559b23vhsf6ryb";
        libraryHaskellDepends = [
          base
          base16-bytestring
          bytestring
          crypton
          ram
        ];
        testHaskellDepends = [
          base
          base16-bytestring
          bytestring
          crypton
          hspec
          ram
        ];
        testToolDepends = [ hspec-discover ];
        doHaddock = false;
        doCheck = false;
        description = "Hybrid Public Key Encryption";
        license = lib.licenses.bsd3;
      };
    http-client =
      {
        mkDerivation,
        array,
        async,
        base,
        base64-bytestring,
        blaze-builder,
        bytestring,
        case-insensitive,
        containers,
        cookie,
        deepseq,
        directory,
        exceptions,
        filepath,
        ghc-prim,
        hspec,
        hspec-discover,
        http-types,
        iproute,
        lib,
        mime-types,
        monad-control,
        network,
        network-uri,
        random,
        stm,
        streaming-commons,
        text,
        time,
        transformers,
        zlib,
      }:
      mkDerivation {
        pname = "http-client";
        version = "0.7.19";
        sha256 = "a02c1be082e8f48c959ac7150a48a405f8d4383e0942639481e84b220f29ad61";
        configureFlags = [ "-fnetwork-uri" ];
        libraryHaskellDepends = [
          array
          async
          base
          base64-bytestring
          blaze-builder
          bytestring
          case-insensitive
          containers
          cookie
          deepseq
          exceptions
          filepath
          ghc-prim
          http-types
          iproute
          mime-types
          network
          network-uri
          random
          stm
          streaming-commons
          text
          time
          transformers
        ];
        testHaskellDepends = [
          async
          base
          blaze-builder
          bytestring
          case-insensitive
          containers
          cookie
          deepseq
          directory
          hspec
          http-types
          monad-control
          network
          network-uri
          streaming-commons
          text
          time
          transformers
          zlib
        ];
        testToolDepends = [ hspec-discover ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/snoyberg/http-client";
        description = "An HTTP client engine";
        license = lib.licenses.mit;
      };
    http-date =
      {
        mkDerivation,
        array,
        attoparsec,
        base,
        bytestring,
        doctest,
        hspec,
        lib,
        old-locale,
        time,
      }:
      mkDerivation {
        pname = "http-date";
        version = "0.0.11";
        sha256 = "32f923ac1ad9bdfeadce7c52a03c9ba6225ba60dc14137cb1cdf32ea84ccf4d3";
        libraryHaskellDepends = [
          array
          attoparsec
          base
          bytestring
          time
        ];
        testHaskellDepends = [
          base
          bytestring
          doctest
          hspec
          old-locale
          time
        ];
        doHaddock = false;
        doCheck = false;
        description = "HTTP Date parser/formatter";
        license = lib.licenses.bsd3;
      };
    http-semantics =
      {
        mkDerivation,
        array,
        base,
        bytestring,
        case-insensitive,
        http-types,
        lib,
        network,
        network-byte-order,
        stm,
        time-manager,
        utf8-string,
      }:
      mkDerivation {
        pname = "http-semantics";
        version = "0.4.2";
        sha256 = "888b61d4ae9b6473446e4922d38c1c35be499cb9c2c06ade9c3ef6f758571b07";
        libraryHaskellDepends = [
          array
          base
          bytestring
          case-insensitive
          http-types
          network
          network-byte-order
          stm
          time-manager
          utf8-string
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/kazu-yamamoto/http-semantics";
        description = "HTTP semantics library";
        license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
      };
    http-types =
      {
        mkDerivation,
        base,
        bytestring,
        case-insensitive,
        doctest,
        filepath,
        hspec,
        hspec-discover,
        hspec-golden,
        lib,
        QuickCheck,
        quickcheck-instances,
        text,
      }:
      mkDerivation {
        pname = "http-types";
        version = "0.12.6";
        sha256 = "b688042acb4e53f1f5efed26056cf1fdc3ae5dc6b85cfbe321edffc3079c106c";
        libraryHaskellDepends = [
          base
          bytestring
          case-insensitive
          text
        ];
        testHaskellDepends = [
          base
          bytestring
          case-insensitive
          doctest
          filepath
          hspec
          hspec-golden
          QuickCheck
          quickcheck-instances
          text
        ];
        testToolDepends = [ hspec-discover ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/Vlix/http-types";
        description = "Generic HTTP types for Haskell (for both client and server code)";
        license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
      };
    http2 =
      {
        mkDerivation,
        aeson,
        aeson-pretty,
        array,
        async,
        base,
        base16-bytestring,
        bytestring,
        case-insensitive,
        containers,
        criterion,
        crypton,
        directory,
        filepath,
        Glob,
        hspec,
        hspec-discover,
        http-semantics,
        http-types,
        iproute,
        lib,
        network,
        network-byte-order,
        network-control,
        network-run,
        random,
        stm,
        text,
        time-manager,
        typed-process,
        unix-time,
        unordered-containers,
        utf8-string,
        vector,
      }:
      mkDerivation {
        pname = "http2";
        version = "5.4.14";
        sha256 = "3f5bfc4f15fa8ab9e9c586a6ecc0b8cdb0d827c978921bb46b22498295b8de5b";
        configureFlags = [
          "-f-devel"
          "-f-h2spec"
        ];
        isLibrary = true;
        isExecutable = true;
        libraryHaskellDepends = [
          array
          async
          base
          bytestring
          case-insensitive
          containers
          http-semantics
          http-types
          iproute
          network
          network-byte-order
          network-control
          stm
          time-manager
          unix-time
          utf8-string
        ];
        testHaskellDepends = [
          aeson
          aeson-pretty
          async
          base
          base16-bytestring
          bytestring
          crypton
          directory
          filepath
          Glob
          hspec
          http-semantics
          http-types
          network
          network-byte-order
          network-run
          random
          stm
          text
          time-manager
          typed-process
          unordered-containers
          vector
        ];
        testToolDepends = [ hspec-discover ];
        benchmarkHaskellDepends = [
          array
          base
          bytestring
          case-insensitive
          containers
          criterion
          network-byte-order
          stm
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/kazu-yamamoto/http2";
        description = "HTTP/2 library";
        license = lib.licenses.bsd3;
      };
    idna2008 =
      {
        mkDerivation,
        aeson,
        base,
        bytestring,
        containers,
        directory,
        lib,
        primitive,
        tasty,
        tasty-hunit,
        template-haskell,
        text,
        zlib,
      }:
      mkDerivation {
        pname = "idna2008";
        version = "1.0.0.1";
        sha256 = "d6bf359a671971ac5e039c3d620c8580d0a76f0d534e4255b4e9cc2ae79a426b";
        revision = "1";
        editedCabalFile = "10q4zmsbz086ry17rjya5c3vnjmrk6biwi4ynpf2sizqy0x9id6j";
        libraryHaskellDepends = [
          base
          bytestring
          primitive
          template-haskell
          text
        ];
        testHaskellDepends = [
          aeson
          base
          bytestring
          containers
          directory
          primitive
          tasty
          tasty-hunit
          template-haskell
          text
          zlib
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/dnsbase/idna2008";
        description = "Strict IDNA2008 for Haskell";
        license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
      };
    integer-logarithms =
      {
        mkDerivation,
        array,
        base,
        lib,
        QuickCheck,
        smallcheck,
        tasty,
        tasty-quickcheck,
        tasty-smallcheck,
      }:
      mkDerivation {
        pname = "integer-logarithms";
        version = "1.0.5";
        sha256 = "66dff6f1f778fe1ec689139fe125cd4e6a95643734c651c891eafa2c50669459";
        configureFlags = [
          "-f-check-bounds"
          "-finteger-gmp"
        ];
        libraryHaskellDepends = [
          array
          base
        ];
        testHaskellDepends = [
          base
          QuickCheck
          smallcheck
          tasty
          tasty-quickcheck
          tasty-smallcheck
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/haskellari/integer-logarithms";
        description = "Integer logarithms";
        license = lib.licenses.mit;
      };
    iproute =
      {
        mkDerivation,
        appar,
        base,
        byteorder,
        bytestring,
        containers,
        hspec,
        hspec-discover,
        lib,
        network,
        QuickCheck,
        safe,
      }:
      mkDerivation {
        pname = "iproute";
        version = "1.7.15";
        sha256 = "18a331a7e0e6f9dc89a2da95577b0d76bd2690b8f832b72b46d6cc9b667b4ba5";
        libraryHaskellDepends = [
          appar
          base
          byteorder
          bytestring
          containers
          network
        ];
        testHaskellDepends = [
          appar
          base
          byteorder
          bytestring
          containers
          hspec
          network
          QuickCheck
          safe
        ];
        testToolDepends = [ hspec-discover ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://www.mew.org/~kazu/proj/iproute/";
        description = "IP Routing Table";
        license = lib.licenses.bsd3;
      };
    lucid =
      {
        mkDerivation,
        base,
        bifunctors,
        blaze-builder,
        bytestring,
        containers,
        criterion,
        deepseq,
        hashable,
        hspec,
        HUnit,
        lib,
        mmorph,
        mtl,
        parsec,
        text,
        transformers,
      }:
      mkDerivation {
        pname = "lucid";
        version = "2.11.20260427";
        sha256 = "6df595e65d46f018d8c4a7dc812523672c362ad1bedb583a4bf1c28f1b46b295";
        libraryHaskellDepends = [
          base
          blaze-builder
          bytestring
          containers
          hashable
          mmorph
          mtl
          text
          transformers
        ];
        testHaskellDepends = [
          base
          bifunctors
          hspec
          HUnit
          mtl
          parsec
          text
        ];
        benchmarkHaskellDepends = [
          base
          blaze-builder
          bytestring
          criterion
          deepseq
          text
          transformers
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/chrisdone/lucid";
        description = "Clear to write, read and edit DSL for HTML";
        license = lib.licenses.bsd3;
      };
    mime-types =
      {
        mkDerivation,
        base,
        bytestring,
        containers,
        lib,
        text,
      }:
      mkDerivation {
        pname = "mime-types";
        version = "0.1.2.2";
        sha256 = "e56e474778d72c387039d3514b52a9af3485f4abe31e62096f381485af494940";
        libraryHaskellDepends = [
          base
          bytestring
          containers
          text
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/yesodweb/wai";
        description = "Basic mime-type handling types and functions";
        license = lib.licenses.mit;
      };
    mmorph =
      {
        mkDerivation,
        base,
        lib,
        mtl,
        transformers,
        transformers-compat,
      }:
      mkDerivation {
        pname = "mmorph";
        version = "1.2.2";
        sha256 = "dd6f2d2b3b6776544fc6fefe914c9ba4016ca911755383ec639d6ede417b9faf";
        revision = "2";
        editedCabalFile = "0kvgdpmj3328ll3kp7wm9mvrr8vvw1fp7vzd701z8pm99319f359";
        libraryHaskellDepends = [
          base
          mtl
          transformers
          transformers-compat
        ];
        doHaddock = false;
        doCheck = false;
        description = "Monad morphisms";
        license = lib.licenses.bsd3;
      };
    monad-control =
      {
        mkDerivation,
        base,
        lib,
        stm,
        transformers,
        transformers-base,
        transformers-compat,
      }:
      mkDerivation {
        pname = "monad-control";
        version = "1.0.3.1";
        sha256 = "ae0baea04d99375ef788140367179994a7178d400a8ce0d9026846546772713c";
        libraryHaskellDepends = [
          base
          stm
          transformers
          transformers-base
          transformers-compat
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/basvandijk/monad-control";
        description = "Lift control operations, like exception catching, through monad transformers";
        license = lib.licenses.bsd3;
      };
    network =
      {
        mkDerivation,
        base,
        bytestring,
        deepseq,
        directory,
        hspec,
        hspec-discover,
        HUnit,
        lib,
        QuickCheck,
        stm,
        temporary,
      }:
      mkDerivation {
        pname = "network";
        version = "3.2.17.0";
        sha256 = "b2f5bdffe7ee75095077c463434affcc5f126a47efa2d79eeb537254a6cc0c07";
        configureFlags = [ "-f-devel" ];
        libraryHaskellDepends = [
          base
          bytestring
          deepseq
          directory
          stm
        ];
        testHaskellDepends = [
          base
          bytestring
          directory
          hspec
          HUnit
          QuickCheck
          stm
          temporary
        ];
        testToolDepends = [ hspec-discover ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/haskell/network";
        description = "Low-level networking interface";
        license = lib.licenses.bsd3;
      };
    network-byte-order =
      {
        mkDerivation,
        base,
        bytestring,
        lib,
      }:
      mkDerivation {
        pname = "network-byte-order";
        version = "0.1.8";
        sha256 = "529766816e9e3fdb82fe1b147f8499ef482c30d15330d72088d8216ef640e741";
        libraryHaskellDepends = [
          base
          bytestring
        ];
        doHaddock = false;
        doCheck = false;
        description = "Network byte order utilities";
        license = lib.licenses.bsd3;
      };
    network-control =
      {
        mkDerivation,
        base,
        hspec,
        hspec-discover,
        lib,
        pretty-simple,
        psqueues,
        QuickCheck,
        text,
        unix-time,
      }:
      mkDerivation {
        pname = "network-control";
        version = "0.1.7";
        sha256 = "05d40d381e5c72beefb209b7e82877b457fbca2880e60ed849bad480b6795b10";
        libraryHaskellDepends = [
          base
          psqueues
          unix-time
        ];
        testHaskellDepends = [
          base
          hspec
          pretty-simple
          QuickCheck
          text
        ];
        testToolDepends = [ hspec-discover ];
        doHaddock = false;
        doCheck = false;
        description = "Library to control network protocols";
        license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
      };
    network-uri =
      {
        mkDerivation,
        base,
        criterion,
        deepseq,
        HUnit,
        lib,
        parsec,
        QuickCheck,
        tasty,
        tasty-hunit,
        tasty-quickcheck,
        template-haskell,
        th-compat,
      }:
      mkDerivation {
        pname = "network-uri";
        version = "2.6.4.2";
        sha256 = "9c188973126e893250b881f20e8811dca06c223c23402b06f7a1f2e995797228";
        revision = "1";
        editedCabalFile = "12350bi5sqamk1mdgkm757q3p2q96bvhm2yvl98mcawnfdrvbzvg";
        libraryHaskellDepends = [
          base
          deepseq
          parsec
          template-haskell
          th-compat
        ];
        testHaskellDepends = [
          base
          HUnit
          QuickCheck
          tasty
          tasty-hunit
          tasty-quickcheck
        ];
        benchmarkHaskellDepends = [
          base
          criterion
          deepseq
          HUnit
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/haskell/network-uri";
        description = "URI manipulation";
        license = lib.licenses.bsd3;
      };
    old-locale =
      {
        mkDerivation,
        base,
        lib,
      }:
      mkDerivation {
        pname = "old-locale";
        version = "1.0.0.7";
        sha256 = "dbaf8bf6b888fb98845705079296a23c3f40ee2f449df7312f7f7f1de18d7b50";
        revision = "2";
        editedCabalFile = "04b9vn007hlvsrx4ksd3r8r3kbyaj2kvwxchdrmd4370qzi8p6gs";
        libraryHaskellDepends = [ base ];
        doHaddock = false;
        doCheck = false;
        description = "locale library";
        license = lib.licenses.bsd3;
      };
    optparse-applicative =
      {
        mkDerivation,
        base,
        lib,
        prettyprinter,
        prettyprinter-ansi-terminal,
        process,
        QuickCheck,
        text,
        transformers,
      }:
      mkDerivation {
        pname = "optparse-applicative";
        version = "0.19.0.0";
        sha256 = "cf16aeefd821730c7738447fa7c6b7ada7ca1c9cc25400d64ef283294d345871";
        revision = "1";
        editedCabalFile = "1hvcdhc7m9f3qh70cqhrjf0qszyv0dj8fvl2i3fpr3s9ybdwn7ac";
        configureFlags = [ "-fprocess" ];
        libraryHaskellDepends = [
          base
          prettyprinter
          prettyprinter-ansi-terminal
          process
          text
          transformers
        ];
        testHaskellDepends = [
          base
          QuickCheck
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/pcapriotti/optparse-applicative";
        description = "Utilities and combinators for parsing command line options";
        license = lib.licenses.bsd3;
      };
    prettyprinter =
      {
        mkDerivation,
        ansi-wl-pprint,
        base,
        base-compat,
        bytestring,
        containers,
        deepseq,
        doctest,
        lib,
        mtl,
        pgp-wordlist,
        QuickCheck,
        quickcheck-instances,
        random,
        tasty,
        tasty-bench,
        tasty-hunit,
        tasty-quickcheck,
        text,
      }:
      mkDerivation {
        pname = "prettyprinter";
        version = "1.7.2";
        sha256 = "f04eb6fd865512ad8672da1e8bfcea1c384509fc2f662c41b7ac39d7898706ee";
        configureFlags = [
          "-f-buildreadme"
          "-ftext"
        ];
        isLibrary = true;
        isExecutable = true;
        libraryHaskellDepends = [
          base
          text
        ];
        testHaskellDepends = [
          base
          bytestring
          doctest
          pgp-wordlist
          QuickCheck
          quickcheck-instances
          tasty
          tasty-hunit
          tasty-quickcheck
          text
        ];
        benchmarkHaskellDepends = [
          ansi-wl-pprint
          base
          base-compat
          containers
          deepseq
          mtl
          QuickCheck
          random
          tasty-bench
          text
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://github.com/quchen/prettyprinter";
        description = "A modern, easy to use, well-documented, extensible pretty-printer";
        license = lib.licenses.bsd2;
      };
    prettyprinter-ansi-terminal =
      {
        mkDerivation,
        ansi-terminal,
        base,
        base-compat,
        containers,
        deepseq,
        doctest,
        lib,
        prettyprinter,
        QuickCheck,
        tasty-bench,
        text,
      }:
      mkDerivation {
        pname = "prettyprinter-ansi-terminal";
        version = "1.1.4";
        sha256 = "912cd340d5c2583111e2eaeb9aa03b87551ca2e3dd78bbfd346756b9f1e6c9fe";
        configureFlags = [ "-ftext" ];
        libraryHaskellDepends = [
          ansi-terminal
          base
          prettyprinter
          text
        ];
        testHaskellDepends = [
          base
          doctest
        ];
        benchmarkHaskellDepends = [
          base
          base-compat
          containers
          deepseq
          prettyprinter
          QuickCheck
          tasty-bench
          text
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://github.com/quchen/prettyprinter";
        description = "ANSI terminal backend for the »prettyprinter« package";
        license = lib.licenses.bsd2;
      };
    primitive =
      {
        mkDerivation,
        base,
        base-orphans,
        containers,
        deepseq,
        lib,
        QuickCheck,
        quickcheck-classes-base,
        tagged,
        tasty,
        tasty-bench,
        tasty-quickcheck,
        template-haskell,
        transformers,
        transformers-compat,
      }:
      mkDerivation {
        pname = "primitive";
        version = "0.9.1.0";
        sha256 = "44b4de41813c7bc5db8a57f87c3612a069b65086946268ba165097252ebd3d76";
        revision = "1";
        editedCabalFile = "1w1rsak97k5sp1sg25kgxcxwbi90mbdrr9hzm1dyzijvf4n24svm";
        libraryHaskellDepends = [
          base
          deepseq
          template-haskell
          transformers
        ];
        testHaskellDepends = [
          base
          base-orphans
          QuickCheck
          quickcheck-classes-base
          tagged
          tasty
          tasty-quickcheck
          transformers
          transformers-compat
        ];
        benchmarkHaskellDepends = [
          base
          containers
          deepseq
          tasty-bench
          transformers
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/haskell/primitive";
        description = "Primitive memory-related operations";
        license = lib.licenses.bsd3;
      };
    psqueues =
      {
        mkDerivation,
        base,
        criterion,
        deepseq,
        hashable,
        HUnit,
        lib,
        PSQueue,
        QuickCheck,
        random,
        tagged,
        tasty,
        tasty-hunit,
        tasty-quickcheck,
      }:
      mkDerivation {
        pname = "psqueues";
        version = "0.2.8.3";
        sha256 = "10bcbe9aeb3ca00d72e86d940cf91b021b83f908885375120d4d51d0240ad076";
        revision = "2";
        editedCabalFile = "00hii480f8051pk3al07hyzz3b5kf7w8xbri5n2lwd2akms9iqgn";
        libraryHaskellDepends = [
          base
          deepseq
          hashable
        ];
        testHaskellDepends = [
          base
          deepseq
          hashable
          HUnit
          QuickCheck
          tagged
          tasty
          tasty-hunit
          tasty-quickcheck
        ];
        benchmarkHaskellDepends = [
          base
          criterion
          deepseq
          hashable
          PSQueue
          random
        ];
        doHaddock = false;
        doCheck = false;
        description = "Pure priority search queues";
        license = lib.licenses.bsd3;
      };
    ram =
      {
        mkDerivation,
        base,
        bytestring,
        deepseq,
        ghc-prim,
        lib,
        QuickCheck,
        tasty,
      }:
      mkDerivation {
        pname = "ram";
        version = "0.22.1";
        sha256 = "72474962349dd101b970cc46bcc06c799f7311d228e7b59f1a44f81427159f70";
        libraryHaskellDepends = [
          base
          bytestring
          deepseq
          ghc-prim
        ];
        testHaskellDepends = [
          base
          bytestring
          QuickCheck
          tasty
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/jappeace/ram";
        description = "memory and related abstraction stuff";
        license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
      };
    random =
      {
        mkDerivation,
        base,
        bytestring,
        containers,
        deepseq,
        lib,
        mtl,
        primitive,
        rdtsc,
        smallcheck,
        split,
        splitmix,
        stm,
        tasty,
        tasty-bench,
        tasty-hunit,
        tasty-smallcheck,
        time,
        transformers,
      }:
      mkDerivation {
        pname = "random";
        version = "1.3.1";
        sha256 = "d840ac83f265b0cfa2a678f8ec78627eb50cf9be2f067c52c8a4239c29b71a35";
        revision = "1";
        editedCabalFile = "0a5b01i1caslzfa7nh5yjq5rafrdz20nakb0z8s1n7bk12z1skgn";
        libraryHaskellDepends = [
          base
          bytestring
          deepseq
          mtl
          splitmix
          transformers
        ];
        testHaskellDepends = [
          base
          bytestring
          containers
          smallcheck
          stm
          tasty
          tasty-hunit
          tasty-smallcheck
          transformers
        ];
        benchmarkHaskellDepends = [
          base
          mtl
          primitive
          rdtsc
          split
          splitmix
          tasty-bench
          time
        ];
        doHaddock = false;
        doCheck = false;
        description = "Pseudo-random number generation";
        license = lib.licenses.bsd3;
      };
    recv =
      {
        mkDerivation,
        base,
        bytestring,
        hspec,
        hspec-discover,
        lib,
        network,
        stm,
      }:
      mkDerivation {
        pname = "recv";
        version = "0.1.4";
        sha256 = "71873737fbf30225f24d9a5a43426f2dd7414acf21e34e54e28935288a833886";
        libraryHaskellDepends = [
          base
          bytestring
          network
          stm
        ];
        testHaskellDepends = [
          base
          bytestring
          hspec
          network
          stm
        ];
        testToolDepends = [ hspec-discover ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://github.com/yesodweb/wai";
        description = "Efficient network recv";
        license = lib.licenses.bsd3;
      };
    scientific =
      {
        mkDerivation,
        base,
        binary,
        bytestring,
        containers,
        criterion,
        deepseq,
        hashable,
        integer-logarithms,
        lib,
        primitive,
        QuickCheck,
        tasty,
        tasty-hunit,
        tasty-quickcheck,
        template-haskell,
        text,
      }:
      mkDerivation {
        pname = "scientific";
        version = "0.3.10.0";
        sha256 = "1d096837ba690ca3712f243472bc9fbb17574f8f29f4caf391a83739401c9016";
        configureFlags = [ "-f-integer-simple" ];
        libraryHaskellDepends = [
          base
          binary
          bytestring
          containers
          deepseq
          hashable
          integer-logarithms
          primitive
          template-haskell
          text
        ];
        testHaskellDepends = [
          base
          binary
          bytestring
          QuickCheck
          tasty
          tasty-hunit
          tasty-quickcheck
          text
        ];
        benchmarkHaskellDepends = [
          base
          criterion
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/basvandijk/scientific";
        description = "Numbers represented using scientific notation";
        license = lib.licenses.bsd3;
      };
    simple-sendfile =
      {
        mkDerivation,
        base,
        bytestring,
        conduit,
        conduit-extra,
        directory,
        easy-file,
        hspec,
        hspec-discover,
        HUnit,
        lib,
        network,
        process,
        resourcet,
        stm,
        unix,
      }:
      mkDerivation {
        pname = "simple-sendfile";
        version = "0.2.34";
        sha256 = "d7ffb894a23a6382806850fc370cd837a224c6c2455638d42e50e72ce018c9b3";
        configureFlags = [
          "-fallow-bsd"
          "-f-fallback"
        ];
        libraryHaskellDepends = [
          base
          bytestring
          network
          unix
        ];
        testHaskellDepends = [
          base
          bytestring
          conduit
          conduit-extra
          directory
          easy-file
          hspec
          HUnit
          network
          process
          resourcet
          stm
        ];
        testToolDepends = [ hspec-discover ];
        doHaddock = false;
        doCheck = false;
        description = "Cross platform library for the sendfile system call";
        license = lib.licenses.bsd3;
      };
    splitmix =
      {
        mkDerivation,
        base,
        deepseq,
        HUnit,
        lib,
        template-haskell,
      }:
      mkDerivation {
        pname = "splitmix";
        version = "0.1.3.2";
        sha256 = "a61d4e8b30f5a16526d7d31171b674ae7924d2207f378060d13363bd8794de8c";
        configureFlags = [ "-f-optimised-mixer" ];
        libraryHaskellDepends = [
          base
          deepseq
        ];
        testHaskellDepends = [
          base
          HUnit
          template-haskell
        ];
        doHaddock = false;
        doCheck = false;
        description = "Fast Splittable PRNG";
        license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
      };
    sqlite-simple =
      {
        mkDerivation,
        attoparsec,
        base,
        base16-bytestring,
        blaze-builder,
        blaze-textual,
        bytestring,
        containers,
        direct-sqlite,
        exceptions,
        HUnit,
        lib,
        Only,
        template-haskell,
        text,
        time,
        transformers,
      }:
      mkDerivation {
        pname = "sqlite-simple";
        version = "0.4.19.0";
        sha256 = "38727d16060909a2b65c15914ba58a68d88fe9919c547078e701e50635e9323a";
        libraryHaskellDepends = [
          attoparsec
          base
          blaze-builder
          blaze-textual
          bytestring
          containers
          direct-sqlite
          exceptions
          Only
          template-haskell
          text
          time
          transformers
        ];
        testHaskellDepends = [
          base
          base16-bytestring
          bytestring
          direct-sqlite
          HUnit
          text
          time
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://github.com/nurpax/sqlite-simple";
        description = "Mid-Level SQLite client library";
        license = lib.licenses.bsd3;
      };
    streaming-commons =
      {
        mkDerivation,
        array,
        async,
        base,
        bytestring,
        deepseq,
        directory,
        gauge,
        hspec,
        hspec-discover,
        lib,
        network,
        process,
        QuickCheck,
        random,
        stm,
        text,
        transformers,
        unix,
        zlib,
      }:
      mkDerivation {
        pname = "streaming-commons";
        version = "0.2.3.1";
        sha256 = "33d16c0c6080795800d9f0e490203ea3e50bd5034e5d077a0ddc04d33ea4dc6e";
        configureFlags = [ "-f-use-bytestring-builder" ];
        libraryHaskellDepends = [
          array
          async
          base
          bytestring
          directory
          network
          process
          random
          stm
          text
          transformers
          unix
          zlib
        ];
        testHaskellDepends = [
          array
          async
          base
          bytestring
          deepseq
          hspec
          network
          QuickCheck
          text
          unix
          zlib
        ];
        testToolDepends = [ hspec-discover ];
        benchmarkHaskellDepends = [
          base
          bytestring
          deepseq
          gauge
          text
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/fpco/streaming-commons";
        description = "Common lower-level functions needed by various streaming data libraries";
        license = lib.licenses.mit;
      };
    tagged =
      {
        mkDerivation,
        base,
        deepseq,
        lib,
        template-haskell,
      }:
      mkDerivation {
        pname = "tagged";
        version = "0.8.10";
        sha256 = "17ef791eb4caf314a3b4b158827a0f1f4b695c2a24af0875f09e3d8c10f56c5d";
        revision = "2";
        editedCabalFile = "1mnw6s8w4nf9swy4yq0yy64yrxc7qf5d0fl04xdzb1x1jqf98pa3";
        configureFlags = [
          "-fdeepseq"
          "-ftemplate-haskell"
        ];
        libraryHaskellDepends = [
          base
          deepseq
          template-haskell
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://github.com/ekmett/tagged";
        description = "Haskell 98 phantom types to avoid unsafely passing dummy arguments";
        license = lib.licenses.bsd3;
      };
    tasty =
      {
        mkDerivation,
        ansi-terminal,
        base,
        containers,
        lib,
        optparse-applicative,
        stm,
        tagged,
        transformers,
        unix,
      }:
      mkDerivation {
        pname = "tasty";
        version = "1.5.4";
        sha256 = "c76120141bd61c4418b3ed5efc5fe3094186d47cfe12d7be552320139f52c6c7";
        revision = "1";
        editedCabalFile = "0xfk9hprixy805zigiiwapqdns0vmi74lz4r79z1qmb1w0wfyr90";
        configureFlags = [ "-funix" ];
        libraryHaskellDepends = [
          ansi-terminal
          base
          containers
          optparse-applicative
          stm
          tagged
          transformers
          unix
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/UnkindPartition/tasty";
        description = "Modern and extensible testing framework";
        license = lib.licenses.mit;
      };
    tasty-hunit =
      {
        mkDerivation,
        base,
        call-stack,
        lib,
        tasty,
      }:
      mkDerivation {
        pname = "tasty-hunit";
        version = "0.10.2";
        sha256 = "5af01fa7c1ef98b324da062e36f79986a8b1b83ff0cf6fd53f95d976b41e03f6";
        libraryHaskellDepends = [
          base
          call-stack
          tasty
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/UnkindPartition/tasty";
        description = "HUnit support for the Tasty test framework";
        license = lib.licenses.mit;
      };
    tasty-quickcheck =
      {
        mkDerivation,
        base,
        lib,
        optparse-applicative,
        QuickCheck,
        random,
        regex-tdfa,
        tagged,
        tasty,
        tasty-hunit,
      }:
      mkDerivation {
        pname = "tasty-quickcheck";
        version = "0.11.1";
        sha256 = "e3d4de7455ed342f8874d84686def897b8a316ce198461da18106d8a1f63246a";
        revision = "7";
        editedCabalFile = "0wihnc56h8qmr4swxbc22svinn1f5k8l6i6w3wvh3lisfkbif1av";
        libraryHaskellDepends = [
          base
          optparse-applicative
          QuickCheck
          random
          tagged
          tasty
        ];
        testHaskellDepends = [
          base
          QuickCheck
          regex-tdfa
          tasty
          tasty-hunit
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/UnkindPartition/tasty";
        description = "QuickCheck support for the Tasty test framework";
        license = lib.licenses.mit;
      };
    temporary =
      {
        mkDerivation,
        base,
        base-compat,
        directory,
        exceptions,
        filepath,
        lib,
        random,
        tasty,
        tasty-hunit,
        transformers,
        unix,
      }:
      mkDerivation {
        pname = "temporary";
        version = "1.3";
        sha256 = "8c442993694b5ffca823ce864af95bd2841fb5264ee511c61cf48cc71d879890";
        libraryHaskellDepends = [
          base
          directory
          exceptions
          filepath
          random
          transformers
          unix
        ];
        testHaskellDepends = [
          base
          base-compat
          directory
          filepath
          tasty
          tasty-hunit
          unix
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/feuerbach/temporary";
        description = "Portable temporary file and directory support";
        license = lib.licenses.bsd3;
      };
    text-short =
      {
        mkDerivation,
        base,
        binary,
        bytestring,
        deepseq,
        ghc-prim,
        hashable,
        lib,
        tasty,
        tasty-hunit,
        tasty-quickcheck,
        template-haskell,
        text,
      }:
      mkDerivation {
        pname = "text-short";
        version = "0.1.6.1";
        sha256 = "83669f402354274fbcdc75126443af733267b955e451f72c0c6d86ae8da87416";
        configureFlags = [ "-f-asserts" ];
        libraryHaskellDepends = [
          base
          binary
          bytestring
          deepseq
          ghc-prim
          hashable
          template-haskell
          text
        ];
        testHaskellDepends = [
          base
          binary
          bytestring
          tasty
          tasty-hunit
          tasty-quickcheck
          text
        ];
        doHaddock = false;
        doCheck = false;
        description = "Memory-efficient representation of Unicode text strings";
        license = lib.licenses.bsd3;
      };
    th-compat =
      {
        mkDerivation,
        base,
        hspec,
        hspec-discover,
        lib,
        mtl,
        template-haskell,
      }:
      mkDerivation {
        pname = "th-compat";
        version = "0.1.7";
        sha256 = "9e26f12230d38ae56dcf94f8c139799dc3b7376f3434d35ce74847a0a24fd5ff";
        libraryHaskellDepends = [
          base
          template-haskell
        ];
        testHaskellDepends = [
          base
          hspec
          mtl
          template-haskell
        ];
        testToolDepends = [ hspec-discover ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/haskell-compat/th-compat";
        description = "Backward- (and forward-)compatible Quote and Code types";
        license = lib.licenses.bsd3;
      };
    time-hourglass =
      {
        mkDerivation,
        base,
        deepseq,
        lib,
        tasty,
        tasty-bench,
        tasty-hunit,
        tasty-quickcheck,
        time,
      }:
      mkDerivation {
        pname = "time-hourglass";
        version = "0.3.0";
        sha256 = "9c7c7c74dda5033160328606cb3e8724201abadf9a140271c73c89a2612b9d22";
        libraryHaskellDepends = [
          base
          deepseq
        ];
        testHaskellDepends = [
          base
          deepseq
          tasty
          tasty-hunit
          tasty-quickcheck
          time
        ];
        benchmarkHaskellDepends = [
          base
          deepseq
          tasty-bench
          time
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/mpilgrem/time-hourglass";
        description = "A simple and efficient time library";
        license = lib.licenses.bsd3;
      };
    time-manager =
      {
        mkDerivation,
        base,
        containers,
        hspec,
        HUnit,
        lib,
        stm,
      }:
      mkDerivation {
        pname = "time-manager";
        version = "0.5.3";
        sha256 = "ac4a5c984ac63c6da81e0b44fc1df8a72fcd22a08fb3a49c2f20976b7d539ca3";
        libraryHaskellDepends = [
          base
          containers
          stm
        ];
        testHaskellDepends = [
          base
          containers
          hspec
          HUnit
          stm
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://github.com/yesodweb/wai";
        description = "Scalable timer";
        license = lib.licenses.mit;
      };
    tls =
      {
        mkDerivation,
        async,
        base,
        base16-bytestring,
        base64-bytestring,
        bytestring,
        cereal,
        crypton,
        crypton-asn1-encoding,
        crypton-asn1-types,
        crypton-x509,
        crypton-x509-store,
        crypton-x509-validation,
        data-default,
        ech-config,
        hpke,
        hspec,
        hspec-discover,
        lib,
        mtl,
        network,
        QuickCheck,
        ram,
        random,
        stm,
        time-hourglass,
        transformers,
        unix-time,
        zlib,
      }:
      mkDerivation {
        pname = "tls";
        version = "2.7.1";
        sha256 = "4f171b2154d1eb4459ac9c579e49f0d4d3db46175161f4744a990097cbaf5e1a";
        configureFlags = [ "-f-devel" ];
        isLibrary = true;
        isExecutable = true;
        libraryHaskellDepends = [
          base
          base16-bytestring
          bytestring
          cereal
          crypton
          crypton-asn1-encoding
          crypton-asn1-types
          crypton-x509
          crypton-x509-store
          crypton-x509-validation
          data-default
          ech-config
          hpke
          mtl
          network
          ram
          random
          stm
          transformers
          unix-time
          zlib
        ];
        testHaskellDepends = [
          async
          base
          base64-bytestring
          bytestring
          crypton
          crypton-asn1-types
          crypton-x509
          crypton-x509-validation
          ech-config
          hspec
          network
          QuickCheck
          ram
          stm
          time-hourglass
          zlib
        ];
        testToolDepends = [ hspec-discover ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/haskell-tls/hs-tls";
        description = "TLS protocol native implementation";
        license = lib.licenses.bsd3;
      };
    transformers-base =
      {
        mkDerivation,
        base,
        base-orphans,
        lib,
        stm,
        transformers,
        transformers-compat,
      }:
      mkDerivation {
        pname = "transformers-base";
        version = "0.4.6.1";
        sha256 = "b43de3b3b9d658d504e8a0309356602ddc53c8dad3fdbbc3359abcb5439b41d8";
        configureFlags = [ "-forphaninstances" ];
        libraryHaskellDepends = [
          base
          base-orphans
          stm
          transformers
          transformers-compat
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/mvv/transformers-base";
        description = "Lift computations from the bottom of a transformer stack";
        license = lib.licenses.bsd3;
      };
    transformers-compat =
      {
        mkDerivation,
        base,
        ghc-prim,
        lib,
        transformers,
      }:
      mkDerivation {
        pname = "transformers-compat";
        version = "0.7.2";
        sha256 = "b62c7304c9f3cbc9463d0739aa85cb9489f217ea092b9d625d417514fbcc9d6a";
        configureFlags = [
          "-f-five"
          "-ffive-three"
          "-f-four"
          "-fgeneric-deriving"
          "-fmtl"
          "-f-three"
          "-f-two"
        ];
        libraryHaskellDepends = [
          base
          ghc-prim
          transformers
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "http://github.com/ekmett/transformers-compat/";
        description = "A small compatibility shim for the transformers library";
        license = lib.licenses.bsd3;
      };
    unix-time =
      {
        mkDerivation,
        base,
        binary,
        bytestring,
        hspec,
        hspec-discover,
        lib,
        QuickCheck,
        template-haskell,
        time,
      }:
      mkDerivation {
        pname = "unix-time";
        version = "0.5.0";
        sha256 = "1563609b662309f8939fc9c61a672c5566ae53386999e50f9d85e705138fa85f";
        libraryHaskellDepends = [
          base
          binary
          bytestring
        ];
        testHaskellDepends = [
          base
          bytestring
          hspec
          QuickCheck
          template-haskell
          time
        ];
        testToolDepends = [ hspec-discover ];
        doHaddock = false;
        doCheck = false;
        description = "Unix time parser/formatter and utilities";
        license = lib.licenses.bsd3;
      };
    unliftio-core =
      {
        mkDerivation,
        base,
        lib,
        transformers,
      }:
      mkDerivation {
        pname = "unliftio-core";
        version = "0.2.1.0";
        sha256 = "99384cba8d56d9d61b85e38a313a93ebcdb78be6566367f0930ef580597fe3e3";
        revision = "4";
        editedCabalFile = "0ah7x2k1p5d43iwr2xr12z5fk5jdxb9l7jjd73cr0lwbhmpp78pn";
        libraryHaskellDepends = [
          base
          transformers
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/fpco/unliftio/tree/master/unliftio-core#readme";
        description = "The MonadUnliftIO typeclass for unlifting monads to IO";
        license = lib.licenses.mit;
      };
    unordered-containers =
      {
        mkDerivation,
        base,
        bytestring,
        ChasingBottoms,
        containers,
        deepseq,
        hashable,
        hashmap,
        HUnit,
        lib,
        nothunks,
        QuickCheck,
        random,
        tasty,
        tasty-bench,
        tasty-hunit,
        tasty-quickcheck,
        template-haskell,
      }:
      mkDerivation {
        pname = "unordered-containers";
        version = "0.2.21.1";
        sha256 = "e8ac23020ac14c7f87e8f6f104fe3969c22d4c18e41f5f6270c850b9c03a279a";
        configureFlags = [ "-f-debug" ];
        libraryHaskellDepends = [
          base
          deepseq
          hashable
          template-haskell
        ];
        testHaskellDepends = [
          base
          ChasingBottoms
          containers
          hashable
          HUnit
          nothunks
          QuickCheck
          random
          tasty
          tasty-hunit
          tasty-quickcheck
        ];
        benchmarkHaskellDepends = [
          base
          bytestring
          containers
          deepseq
          hashable
          hashmap
          random
          tasty-bench
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/haskell-unordered-containers/unordered-containers";
        description = "Efficient hashing-based container types";
        license = lib.licenses.bsd3;
      };
    utf8-string =
      {
        mkDerivation,
        base,
        bytestring,
        HUnit,
        lib,
      }:
      mkDerivation {
        pname = "utf8-string";
        version = "1.0.2";
        sha256 = "ee48deada7600370728c4156cb002441de770d0121ae33a68139a9ed9c19b09a";
        libraryHaskellDepends = [
          base
          bytestring
        ];
        testHaskellDepends = [
          base
          HUnit
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/glguy/utf8-string/";
        description = "Support for reading and writing UTF8 Strings";
        license = lib.licenses.bsd3;
      };
    uuid-types =
      {
        mkDerivation,
        base,
        binary,
        bytestring,
        deepseq,
        hashable,
        lib,
        QuickCheck,
        random,
        tasty,
        tasty-hunit,
        tasty-quickcheck,
        template-haskell,
        text,
      }:
      mkDerivation {
        pname = "uuid-types";
        version = "1.0.6.1";
        sha256 = "9f00f278b9711104b6acc1404d9f0d45c1183b4987cf9c07403bebc05c0c3024";
        libraryHaskellDepends = [
          base
          binary
          bytestring
          deepseq
          hashable
          random
          template-haskell
          text
        ];
        testHaskellDepends = [
          base
          binary
          bytestring
          QuickCheck
          tasty
          tasty-hunit
          tasty-quickcheck
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/haskell-hvr/uuid";
        description = "Type definitions for Universally Unique Identifiers";
        license = lib.licenses.bsd3;
      };
    vault =
      {
        mkDerivation,
        base,
        containers,
        hashable,
        hspec,
        lib,
        unordered-containers,
      }:
      mkDerivation {
        pname = "vault";
        version = "0.3.2.0";
        sha256 = "8ee4c8e71feb26841e667ee23e41d7a380f64c14703da93b3a4ea9164da79023";
        configureFlags = [ "-fuseghc" ];
        libraryHaskellDepends = [
          base
          containers
          hashable
          unordered-containers
        ];
        testHaskellDepends = [
          base
          hspec
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/HeinrichApfelmus/vault";
        description = "a persistent store for values of arbitrary types";
        license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
      };
    vector =
      {
        mkDerivation,
        base,
        base-orphans,
        deepseq,
        doctest,
        lib,
        primitive,
        QuickCheck,
        random,
        tasty,
        tasty-bench,
        tasty-hunit,
        tasty-inspection-testing,
        tasty-quickcheck,
        template-haskell,
        transformers,
        vector-stream,
      }:
      mkDerivation {
        pname = "vector";
        version = "0.13.2.0";
        sha256 = "28f203c786cbf8ac6dc3fea3378ec36f34173d505fb4a1dd60fc8418ad91c423";
        revision = "5";
        editedCabalFile = "0hk93sac2m7svblxkcy0k00x8zh5nl0gs55ki6ncwcgfh3jjvh9y";
        configureFlags = [
          "-fboundschecks"
          "-f-internalchecks"
          "-f-unsafechecks"
          "-f-wall"
        ];
        libraryHaskellDepends = [
          base
          deepseq
          primitive
          random
          tasty
          vector-stream
        ];
        testHaskellDepends = [
          base
          base-orphans
          doctest
          primitive
          QuickCheck
          random
          tasty
          tasty-hunit
          tasty-inspection-testing
          tasty-quickcheck
          template-haskell
          transformers
        ];
        benchmarkHaskellDepends = [
          base
          random
          tasty
          tasty-bench
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/haskell/vector";
        description = "Efficient Arrays";
        license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
      };
    vector-stream =
      {
        mkDerivation,
        base,
        ghc-prim,
        lib,
      }:
      mkDerivation {
        pname = "vector-stream";
        version = "0.1.0.1";
        sha256 = "d0f507334bdea5431a2f07f525a97f29e76522c32210f5de6d5a2b4f1d42bf7c";
        revision = "4";
        editedCabalFile = "17i8x8vsnb853pagq4zsm6zfgv4zdxk8j1b42ylnj8f72ggycfs8";
        libraryHaskellDepends = [
          base
          ghc-prim
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/haskell/vector";
        description = "Efficient Streams";
        license = lib.licenses.bsd3;
      };
    wai =
      {
        mkDerivation,
        base,
        bytestring,
        hspec,
        hspec-discover,
        http-types,
        lib,
        network,
        text,
        vault,
      }:
      mkDerivation {
        pname = "wai";
        version = "3.2.5";
        sha256 = "7add19f5371a1850f8d785db2401edb144dfb2755a7b1ac4d2337ebc771ed46a";
        libraryHaskellDepends = [
          base
          bytestring
          http-types
          network
          text
          vault
        ];
        testHaskellDepends = [
          base
          bytestring
          hspec
        ];
        testToolDepends = [ hspec-discover ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/yesodweb/wai";
        description = "Web Application Interface";
        license = lib.licenses.mit;
      };
    warp =
      {
        mkDerivation,
        array,
        async,
        auto-update,
        base,
        bsb-http-chunked,
        bytestring,
        case-insensitive,
        containers,
        criterion,
        directory,
        hashable,
        hspec,
        hspec-discover,
        http-client,
        http-date,
        http-semantics,
        http-types,
        http2,
        iproute,
        lib,
        network,
        process,
        QuickCheck,
        recv,
        simple-sendfile,
        stm,
        streaming-commons,
        text,
        time-manager,
        unix,
        vault,
        wai,
        word8,
      }:
      mkDerivation {
        pname = "warp";
        version = "3.4.22";
        sha256 = "3a30156f579fa84cea72c278f9bb35701c48541523d9d3e089cb8e5b9bfd62be";
        configureFlags = [
          "-fallow-sendfilefd"
          "-finclude-warp-version"
          "-f-network-bytestring"
          "-f-warp-debug"
          "-f-x509"
        ];
        libraryHaskellDepends = [
          async
          auto-update
          base
          bsb-http-chunked
          bytestring
          case-insensitive
          containers
          hashable
          http-date
          http-semantics
          http-types
          http2
          iproute
          network
          recv
          simple-sendfile
          stm
          streaming-commons
          text
          time-manager
          unix
          vault
          wai
          word8
        ];
        testHaskellDepends = [
          async
          auto-update
          base
          bsb-http-chunked
          bytestring
          case-insensitive
          containers
          directory
          hashable
          hspec
          http-client
          http-date
          http-semantics
          http-types
          http2
          iproute
          network
          process
          QuickCheck
          recv
          simple-sendfile
          stm
          streaming-commons
          text
          time-manager
          unix
          vault
          wai
          word8
        ];
        testToolDepends = [ hspec-discover ];
        benchmarkHaskellDepends = [
          array
          async
          auto-update
          base
          bsb-http-chunked
          bytestring
          case-insensitive
          containers
          criterion
          hashable
          http-date
          http-types
          http2
          iproute
          network
          recv
          simple-sendfile
          stm
          streaming-commons
          text
          time-manager
          unix
          vault
          wai
          word8
        ];
        doHaddock = false;
        doCheck = false;
        homepage = "https://github.com/yesodweb/wai";
        description = "A fast, light-weight web server for WAI applications";
        license = lib.licenses.mit;
      };
    word8 =
      {
        mkDerivation,
        base,
        bytestring,
        criterion,
        hspec,
        lib,
      }:
      mkDerivation {
        pname = "word8";
        version = "0.1.3";
        sha256 = "2630934c75728bfbf390c1f0206b225507b354f68d4047b06c018a36823b5d8a";
        libraryHaskellDepends = [ base ];
        testHaskellDepends = [
          base
          hspec
        ];
        benchmarkHaskellDepends = [
          base
          bytestring
          criterion
        ];
        doHaddock = false;
        doCheck = false;
        description = "Word8 library";
        license = lib.licenses.bsd3;
      };
    zlib =
      {
        mkDerivation,
        base,
        bytestring,
        lib,
        QuickCheck,
        tasty,
        tasty-quickcheck,
        zlib,
      }:
      mkDerivation {
        pname = "zlib";
        version = "0.7.1.1";
        sha256 = "bf95ab01ed924be800addea195fba5ca97ec69f378368f6ff466bdc29666c1c1";
        revision = "1";
        editedCabalFile = "0vxv71vn1g82n9dmysrbm4z7xwzncp65jpbh9gr9y1anjqzvpn2n";
        configureFlags = [
          "-f-bundled-c-zlib"
          "-fnon-blocking-ffi"
          "-f-pkg-config"
        ];
        libraryHaskellDepends = [
          base
          bytestring
        ];
        librarySystemDepends = [ zlib ];
        testHaskellDepends = [
          base
          bytestring
          QuickCheck
          tasty
          tasty-quickcheck
        ];
        doHaddock = false;
        doCheck = false;
        description = "Compression and decompression in the gzip and zlib formats";
        license = lib.licenses.bsd3;
      };
  };
}
