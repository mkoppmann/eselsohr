# Tasks

The slices run in this order, one at a time, before the next open task of `add-manual-bookmark-web`.
Each one leaves a working application whose responses are unchanged, and gets its own branch and pull request.

## 1. Swap the library

- [x] 1.1 Replace `effectful` with Bluefin in the existing modules.
  - Goal: the Store interfaces are capability values, and no component depends on `effectful-core`; this comes first, because every later task uses the new types.
  - Scope: the pins and the index state of `design.md`; `GrantReader`, `ArticleReader`, and `ArticleWriter` as records with one function per operation; for now, a runner per capability in the runtime, of the form `withArticleReader :: (e1 <: es) => IOE e1 -> Binding -> (forall e. ArticleReader e -> Eff (e :& es) a) -> Eff es a`, built with `useImplIn`; handlers that take capabilities as arguments.
  - Non-goals: moving request handling out of `IO`, changing exports, and changing which code picks the clock and the generator.
  - Likely files: `cabal-v2.project`, `cabal-v2.project.freeze`, `v2/eselsohr-v2.cabal`, `v2/src/Eselsohr/Store.hs`, `v2/runtime/Eselsohr/Store/Runtime.hs`, `v2/web/Eselsohr/Web/Handler.hs`, `v2/web/Eselsohr/Web/Server.hs`, `v2/test/StoreInterface.hs`, `v2/test-sqlite/`.
  - Dependencies: no open pull request edits the web modules or the pins.
  - Completion checks: `scripts/check.sh`; Offline; a freeze diff that only replaces `effectful-core` and `strict-mutable-base` with `bluefin` and `bluefin-internal` and moves the index state; no remaining `effectful-core` or `Effectful` module in `v2/`; a throwaway module that returns a capability from its scope and one that writes with only the readers, both rejected by GHC.
  - Security constraints: the protected operations, their sealed requests, and the result translation stay unchanged.
  - Execution: owns the manifests and the freeze file.
  - Verified on x86-64 Linux with GHC 9.10.3 and Cabal 3.16.1.0: `scripts/check.sh` and Offline passed with 88, 139, and 217 tests, the web suite without any change; the freeze diff is the expected one; a search of `v2/` and the pins found no `effectful-core`, `strict-mutable-base`, or `Effectful` module; GHC rejected throwaway modules that return a reader or an unfinished read from its scope, and one that changes a title with only the readers.
  - Build, Test, and Version passed on Apple Silicon macOS afterward, in [run 51695075813](https://github.com/mkoppmann/eselsohr/actions/runs/51695075813).
  - Unverified: HLS.

## 2. Requests without unrestricted IO

- [x] 2.1 Answer requests from the capabilities of the presented bearer.
  - Goal: routing, handlers, and responses run without `IO` and `IOE`; only the bridge to Warp keeps them.
  - Scope: `Collections`, `Presented`, `present`, and `withHost` in `Eselsohr.Store.Runtime`; `CollectionHost` with the directory and the clock in `Eselsohr.Store.Runtime.Host`, constructed by `Main`; `answer` with the response functions in `Eselsohr.Web.Answer`; the bridge in `Eselsohr.Web.Server`; removal of `bindPresented` and the runners per capability; page views that receive only the two readers.
  - Non-goals: the random generator, new routes or responses, and Warp’s own hooks.
  - Likely files: `v2/eselsohr-v2.cabal`, `v2/runtime/Eselsohr/Store/`, `v2/web/Eselsohr/Web/`, `v2/app/Main.hs`, `v2/test-sqlite/RuntimeTests.hs`, `v2/test-web/`.
  - Dependencies: 1.1.
  - Completion checks: `scripts/check.sh`; a test over a real listener that sends requests of several bearers in parallel, each for its own collection and one at a time per collection, and compares every response with that collection; the existing HTTP tests without changed expectations; the freeze file is unchanged.
  - Security constraints: malformed bearers open no file; each request starts its own `runEff`, so requests share neither state nor capabilities; responses are built from values only.
  - Execution: owns the manifests.
  - Verified on x86-64 Linux with GHC 9.10.3 and Cabal 3.16.1.0: `scripts/check.sh` passed with 91, 139, and 217 tests, the HTTP tests with unchanged expectations, and the freeze file is unchanged.
    The two tests of parallel requests were the only ones that failed after deliberate errors: one after requests shared the last presented bearer, the other after they shared the last one of their collection.
    GHC rejected throwaway modules that return the collections, the capabilities of a bearer, or an unfinished read from their scope, that construct a `CollectionHost` or read its clock with only `Eselsohr.Store.Runtime`, and that import the storage adapter with only the dependencies of the web library.
    No test covers the clock that `Main` passes; an article added through `serve` had the current date.
  - Build, Test, and Version passed on Apple Silicon macOS afterward, in [run 51695075813](https://github.com/mkoppmann/eselsohr/actions/runs/51695075813).
  - Unverified: HLS.

- [x] 2.2 Forbid the bypasses that no code uses.
  - Goal: a way around the module rules that a review has found fails `scripts/check.sh` from then on; this comes before more code moves, because the reviews of three changes came across such bypasses.
  - Scope: `v2/.hlint.yaml` with the restrictions of `design.md` that the code already meets, each with a message that names the rule; the second run of `hlint` in `scripts/check.sh` and in the Quality line of `openspec/config.yaml`; `-Werror=orphans` and `NoForeignFunctionInterface` for the libraries and the executable.
  - Non-goals: disabling default hints, rules for tests or legacy code, and changing code to meet a restriction, which 4.2 adds instead.
  - Likely files: `v2/.hlint.yaml`, `v2/eselsohr-v2.cabal`, `scripts/check.sh`, `openspec/config.yaml`.
  - Dependencies: 2.1.
  - Completion checks: `scripts/check.sh`; for each restriction, a throwaway violation that HLint rejects, also with a qualified import; a throwaway orphan instance and a throwaway foreign import that GHC rejects; a list of the restrictions of `design.md` that are left for 4.2.
  - Security constraints: the configuration contains only restrictions and no `ignore`.
  - Execution: owns the manifests.
  - Verified on x86-64 Linux with GHC 9.12.5 and Cabal 3.16.1.0: `scripts/check.sh` passed with 123, 139, and 240 tests, and the freeze file is unchanged.
    HLint reported 370 generated violations, which cover every restricted module and function with an open, a qualified, and a missing import list, behind a re-export, and below a comment that ignores all hints; GHC found every restricted name.
    `scripts/check.sh quality` rejected a throwaway module in the web library for a module, a function, a host, an ignored hint, a flag, and code behind `CPP`, and passed it without a violation.
    GHC rejected an orphan instance of `:>` and a foreign import in the web library.
    Six modules joined the restrictions of `design.md`, because throwaway programs got around the rules with them: `Control.Monad.ST.Lazy.Unsafe`, `Data.ByteString.Builder.Internal`, `Data.ByteString.Builder.Prim.Internal`, and `Data.Text.Internal.Unsafe` ran IO in pure code, a file handle of `Bluefin.System.IO` ran any IO, and `Type.Reflection.Unsafe` passed a `Char` off as an `Int`.
    The pragma `CPP` joined them too, because it hid a use of `unsafePerformIO` from HLint.
  - Left for 4.2: the name `IO`, which `loadConfig` uses; the functions that read the random generator, which the storage adapter calls; `mkCollectionDirectory`, which the runtime calls; and `doesDirectoryExist`, which `loadConfig` calls.
  - Build, Test, and Version passed on Apple Silicon macOS in [run 51716312547](https://github.com/mkoppmann/eselsohr/actions/runs/51716312547).
    An earlier run failed, because the test “waiting ends in time on a busy processor” took longer than its limit there; this change doesn’t affect it.
  - Unverified: HLS.

## 3. Host authority from the executable

- [x] 3.1 Pass the random generator and the opened directory from `Main`.
  - Goal: no library module picks a generator or opens a directory path that its caller didn’t pass; the clock already comes from `Main` after 2.1.
  - Scope: `hostRandomBytes` in `CollectionHost`; the generator as an argument of `createCollection`, `randomArticleId`, and `Internal.Random`, with the signatures of `design.md`; `mkCollectionDirectory` in `Main` and removal of `resolveDirectory`.
  - Non-goals: moving the adapter into `Eff`, and the configuration.
  - Likely files: `v2/eselsohr-v2.cabal`, `v2/app/Main.hs`, `v2/runtime/Eselsohr/Store/`, `v2/persistence/Eselsohr/Store/SQLite/Articles.hs`, `Create.hs` and `Internal/Random.hs` beside it, `v2/test-sqlite/`, `v2/test-web/`.
  - Dependencies: 2.1; the decision about the [reach of the rules](design.md#reach-of-the-rules).
  - Completion checks: `scripts/check.sh` with a test that adds an article with a fixed clock and generator and reads both values back; the test of two created collections runs with the generator of the operating system; a search shows `getCurrentTime` and `getRandomBytes` only in `Main` and the tests; the freeze file is unchanged.
  - Security constraints: the secret keeps its 256 bits from the operating system’s generator; an addition still samples the clock and the generator inside its transaction.
  - Execution: owns the manifests.
  - Verified on x86-64 Linux with GHC 9.12.5 and Cabal 3.16.1.0: `scripts/check.sh` passed with 123, 139, and 242 tests, and the freeze file is unchanged.
    Outside the tests, only `Main` uses `getCurrentTime`, `getRandomBytes`, and `mkCollectionDirectory`.
    New tests failed after deliberate errors: a secret that repeats half of its bytes, and an identifier drawn before the transaction.
    A review ran additions and creations with generators that failed, blocked, or returned a wrong number of bytes, also cancelled at arbitrary points, and none left a file, an article, or a lock.
    No test covers the clock and the generator that `Main` passes; two collections created with the executable and two articles added through `serve` had different version 4 identifiers and the current date.
  - Build, Test, and Version passed on Apple Silicon macOS in [run 51719517421](https://github.com/mkoppmann/eselsohr/actions/runs/51719517421).
  - Unverified: HLS.
- [x] 3.2 Pass the directory check to `loadConfig`.
  - Goal: configuration loading has no access to the host beyond its two arguments.
  - Scope: the signature of `design.md`, with both arguments supplied by `Main`; tests that need no real directories where a function suffices.
  - Non-goals: new variables or messages.
  - Likely files: `v2/eselsohr-v2.cabal`, `v2/web/Eselsohr/Config.hs`, `v2/app/Main.hs`, `v2/test-web/ConfigTests.hs`.
  - Dependencies: 2.1.
  - Completion checks: `scripts/check.sh`; the web library no longer depends on `directory`.
  - Security constraints: a missing directory still stops the command before it does anything else.
  - Execution: owns the manifests.
  - Verified on x86-64 Linux with GHC 9.12.5 and Cabal 3.16.1.0: `scripts/check.sh` passed with 121, 139, and 242 tests, the web library no longer depends on `directory`, and the freeze file is unchanged.
    The tests failed after nine deliberate errors in the checks, such as a skipped, a swapped, or an early one.
    No test covers the two functions that `Main` passes; the executables before and after the change gave the same output and exit status for `serve` and `create-collection` in 15 configurations with missing directories, regular files, links, and malformed values.
    The test that compared the environment before and after loading is gone, because loading can only look up variables now.
  - Build, Test, and Version passed on Apple Silicon macOS afterward, in [run 51728982990](https://github.com/mkoppmann/eselsohr/actions/runs/51728982990).
  - HLS typechecked these sources afterward, see 5.1.

## 4. Exports and lint restrictions

- [x] 4.1 Narrow the exports.
  - Goal: a module shows its callers only what they use.
  - Scope: the result translations of `Eselsohr.Store.Runtime` move to `Eselsohr.Store.Runtime.Result`, which the runtime and the tests import; exports of any v2 module that neither another module nor a test uses are removed.
  - Non-goals: splitting libraries, renaming, and hiding what only tests use in other modules.
  - Likely files: `v2/eselsohr-v2.cabal`, `v2/runtime/Eselsohr/Store/`, and the export lists of `v2/`.
  - Dependencies: 3.1 and 3.2.
  - Completion checks: `scripts/check.sh`; the pull request lists the exports that only tests use.
  - Security constraints: `CollectionDirectory`, `CollectionHost`, bearers, and sealed requests stay opaque for the web component.
  - Execution: owns the manifests.
  - Verified on x86-64 Linux with GHC 9.12.5 and Cabal 3.16.1.0: `scripts/check.sh` passed with 121, 139, and 242 tests, whose only change is an import, and the freeze file is unchanged.
    GHC’s minimal imports of every v2 module, tests included, showed which exports are unused.
    A type counts as one export with its constructors and fields, because a caller that matches on an error needs all of them.
    `Eselsohr.Web.Handler` is no longer exposed, because only `Eselsohr.Web.Answer` imports it.
    GHC rejected throwaway modules that import a translation from `Eselsohr.Store.Runtime`, construct a `CollectionHost` or `Collections` with only this module, construct a `CollectionDirectory` or a `Bearer`, name the type of a sealed request or use one in another transaction, and import the storage adapter with only the dependencies of the web library.
    A web module that imports `Eselsohr.Store.Runtime.Host` compiles, and only HLint rejects it.
  - Build, Test, and Version passed on Apple Silicon macOS afterward, in [run 51728982990](https://github.com/mkoppmann/eselsohr/actions/runs/51728982990).
  - HLS typechecked these sources afterward, see 5.1.
- [x] 4.2 Add the remaining lint restrictions.
  - Goal: a violation of the module rules fails `scripts/check.sh` where HLint can see it.
  - Scope: the restrictions of `design.md` that 2.2 left out and lists, because the code didn’t meet them yet; the module name `Eselsohr.Store.Runtime` instead of a pattern in the entry for `Eselsohr.Store.Runtime.Host`, because the pattern also admits a web module with such a name.
  - Non-goals: disabling default hints, and rules for tests or legacy code.
  - Likely files: `v2/.hlint.yaml`.
  - Dependencies: 2.2 and 4.1.
  - Completion checks: `scripts/check.sh`; for each new restriction, a throwaway violation that HLint rejects, also with a qualified import; every restriction of `design.md` is configured.
  - Security constraints: the configuration contains only restrictions and no `ignore`.
  - Execution: no manifest changes.
  - Verified on x86-64 Linux with GHC 9.12.5 and HLint 3.10: `scripts/check.sh` passed with 121, 139, and 242 tests, and no code had to change.
    HLint reported 460 generated violations, which cover every restricted module and function with an open, a qualified, and a missing import list, behind a re-export, and below a comment that ignores all hints; GHC found every restricted name.
    It also reported `IO` in 17 other places of a type, such as a field, a type synonym, an instance, and a type application, and three misplaced uses in the adapters: the host in another module of the runtime, the generator in the module that creates collections, and the opening of the directory there.
    `scripts/check.sh quality` rejected a throwaway module in the web library whose signature names `IO`.
    A comparison of `v2/.hlint.yaml` with `design.md` found no restriction left to configure.
    `Network.Wai.Handler.Warp`, `Application`, `Middleware`, `MonadIO`, and `liftIO` joined the restrictions of `design.md`, because throwaway web modules read and wrote files with them without naming `IO`.
  - Not visible to HLint: `IO` in a function without a signature, and SQL functions such as `CURRENT_TIMESTAMP` and `randomblob`, which read the clock and random bytes in the adapter.
  - Build, Test, and Version passed on Apple Silicon macOS afterward, in [run 51728982990](https://github.com/mkoppmann/eselsohr/actions/runs/51728982990).
  - HLS typechecked these sources afterward, see 5.1.

## 5. Review

- [x] 5.1 Compare the type and the exports of every v2 module with the module-authority spec, with fresh eyes; run `scripts/check.sh` and Offline; record macOS and HLS as unverified if they are.
  - Result: one violation, the generated module `Paths_eselsohr_v2` in the domain library, whose functions read the environment in `IO`.
    Nothing called them, and `Eselsohr.Version` now imports `PackageInfo_eselsohr_v2`, which only holds constants.
  - Gaps in the checks, closed as well: GHC now rejects a top-level function without a complete signature.
    HLint rejects `StreamingBody`, a synonym for a function in `IO`, and `encodeWith` and `decodeWith`, which run the `IO` inside the encoding they receive.
    Outside `Main`, it also rejects the handles of the standard output and error and the functions that write to them.
  - Method: the types that GHC infers for every expression, read from its `.hie` files, contain `IO` only in the executable, the storage adapter, `Eselsohr.Store.Runtime` with its module for the host, and `Eselsohr.Web.Server`.
    Every module and each of its SQL statements were read as well: no statement reads the clock or random bytes, no module has mutable state at its top level, and the code that answers GET and HEAD receives only the two capabilities that read.
    Every export is used by another module or a test.
    GHC rejected throwaway modules that return a writing capability or an unfinished deletion from its scope, delete with only the reading capabilities, construct a `CollectionHost` from `Eselsohr.Store.Runtime`, import the storage adapter with the dependencies of the web library, name a checked deletion, or use one in another transaction; the control modules compiled.
  - Verified on x86-64 Linux with GHC 9.12.5 and Cabal 3.16.1.0: `scripts/check.sh` and an Offline build passed with 137, 139, and 256 tests, the freeze file is unchanged, and HLint reported all 544 generated violations.
  - Accepted: Warp reads the clock itself for the `Date` header, which no decision depends on.
  - Build, Test, and Version passed on Apple Silicon macOS, before the fixes in [run 51728982990](https://github.com/mkoppmann/eselsohr/actions/runs/51728982990) and with them in [run 51731217733](https://github.com/mkoppmann/eselsohr/actions/runs/51731217733).
  - HLS 2.15.0.0, compiled with GHC 9.12.5 on x86-64 Linux, typechecked all 59 sources of `v2/` without a failure, with the fixes.
- [x] 5.2 Sync the specs, apply the author’s answer to the open decision if there is one, archive the change, and correct the links to it in `AGENTS.md` and the design of `add-manual-bookmark-web`; in `AGENTS.md`, also update the status and remove the note about code that doesn’t follow the rules yet.
  - The author’s answer is recorded under [Reach of the rules](design.md#reach-of-the-rules): the storage adapter keeps `IO` inside for now.
