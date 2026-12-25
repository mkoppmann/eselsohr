# Tasks

The decisions they consume are settled in `design.md`.
Every task runs in normal Code mode in the main checkout, in order; none needs a separate branch or worktree, because each builds on the previous one and 1.1 changes the freeze file.
Each task ends with Diff checks and a report of the commands run, their results, and the unverified cases.

## 1. Validated configuration and local listener

Until task 3.2 connects the Store, every bearer route answers with the invalid-link page, so this slice serves only fixed pages.

- [x] 1.1 Add the web dependencies and the component skeleton.
  - Goal: pin `wai`, `warp`, `http-types`, and `lucid` and create the private library `web` and the test suite `eselsohr-v2-web-test`; it comes first because every later task builds on them, and freeze changes must be serialized.
  - Scope: `build-depends` and components in `v2/eselsohr-v2.cabal`, a regenerated `cabal-v2.project.freeze`, a `web/` module with its Haddock header, and a `test-web/Main.hs` with one smoke test; the executable depends on `web`.
  - Non-goals: `crypton`, which task 2.1 adds; any route, page, or configuration code.
  - Likely files: `v2/eselsohr-v2.cabal`, `cabal-v2.project.freeze`, `v2/web/Eselsohr/Web/Server.hs`, `v2/test-web/Main.hs`.
  - Dependencies: Hackage access for the solver and downloads at the pinned index state; no host tool installation.
  - Completion checks: Build; Test, with the smoke test selected and passing; Offline; the freeze diff adds about the 40 packages of the earlier solve and changes no existing pin, with any difference recorded; `web` lists neither `sqlite-internal`, `direct-sqlite`, nor `sqlite-simple`; Quality; HLS.
  - Security constraints: no change to the index state or to existing pins, and no network access beyond Hackage.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0: the freeze diff adds exactly the 40 packages of the earlier solve and removes or changes no pin; Build passed; Test passed 1, 184, and 135 tests, including the selected smoke test; Build and Test with `--offline` passed, and a repeated offline `cabal freeze` was byte-identical; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 34 files after `hie.yaml` mapped `v2/web` and `v2/test-web` to their components; `git diff --check` passed.
  - Unverified: x86-64 Linux; the skeleton module holds the fixed security header list that task 1.5 applies.
- [x] 1.2 Parse configuration values purely.
  - Goal: `Eselsohr.Config` turns the three variable values into a validated configuration or an error naming the variable; it precedes loading because loading only supplies the values.
  - Scope: the listener's `host:port` with a name, dotted IPv4, or bracketed IPv6 host and a port from 1 through 65535; the exact public origin with its loopback rule for `http`; required values and the listener default; error values that name the variable and the problem.
  - Non-goals: reading the environment, checking directories, or resolving names.
  - Likely files: `v2/web/Eselsohr/Config.hs`, `v2/test-web/ConfigTests.hs`.
  - Dependencies: 1.1.
  - Completion checks: Build; Test with a pattern selecting the configuration tests, covering missing and malformed values, IPv6 brackets, ports 0 and 65536, uppercase letters, a trailing slash, a path, user information, query and fragment, and loopback and non-loopback hosts with each scheme; Quality; HLS.
  - Security constraints: parse totally without exceptions; error messages may repeat configuration text, because configuration holds no bearer.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0: Build passed; Test with `-p Configuration` selected and passed 13 tests, and the full Test passed 135, 14, and 184 tests; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 36 files; `git diff --check` passed.
  - Unverified: x86-64 Linux; error messages repeat no configured text, which the design allowed but did not require; loopback detection accepts only the spellings `localhost`, `127.` addresses, and `[::1]`, so other spellings of the IPv6 loopback count as non-loopback.
- [x] 1.3 Load configuration from the environment and the filesystem.
  - Goal: a loading step reads the variables through a supplied lookup function and checks that the data directory and its `collections` directory exist; it gives the server and `create-collection` one entry point.
  - Scope: the lookup function, production use of `lookupEnv`, and directory checks that create nothing and reject regular files.
  - Non-goals: opening collections, which `mkCollectionDirectory` does in later slices, and resolving the listener name, which task 1.6 leaves to Warp.
  - Likely files: `v2/web/Eselsohr/Config.hs`, `v2/test-web/ConfigTests.hs`.
  - Dependencies: 1.2.
  - Completion checks: Build; Test with temporary directories for a missing data directory, a regular file, and a missing `collections` directory, checking that no directory appears, and with the real environment compared before and after loading to show unrelated variables unchanged; Quality; HLS.
  - Security constraints: never unset or set environment variables; never rewrite a path between file and directory forms.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0: Build passed; Test with `-p Loading` selected and passed 7 tests, and the full Test passed 135, 21, and 184 tests; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 36 files; `git diff --check` passed.
  - Unverified: x86-64 Linux; symlinked data and collections directories are accepted because `doesDirectoryExist` follows links, and `mkCollectionDirectory` resolves them later; a directory removed after loading is detected only when a collection is opened.
- [x] 1.4 Add the route function and the fixed pages.
  - Goal: `Eselsohr.Web.Route` maps a method and path segments to the routes of the design, and `Eselsohr.Web.Html` renders the invalid-link page, the deletion notice, and the error pages; the server in 1.5 needs both.
  - Scope: a pure, total route function in which HEAD matches like GET, a trailing slash or extra segment matches nothing, and the bearer stays raw text; Lucid pages with fixed text and no request data.
  - Non-goals: parsing bearers, which needs `store-runtime` in task 2.2; the bearer page; reading query parameters.
  - Likely files: `v2/web/Eselsohr/Web/Route.hs`, `v2/web/Eselsohr/Web/Html.hs`, `v2/test-web/RouteTests.hs`.
  - Dependencies: 1.1.
  - Completion checks: Build; Test with a pattern selecting the route and page tests, including a property that generated paths outside the route table match nothing and that every route accepts only its listed methods, and checks that no page contains a script element; Quality; HLS.
  - Security constraints: no page renders request data; the route table admits only bearer routes and the deletion notice.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0: Build passed; Test with `-p Routes` selected and passed 8 tests, including the table property with at least 5% matching requests checked by `checkCoverage`, and the full Test passed 135, 29, and 184 tests; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 39 files; `git diff --check` passed.
  - Unverified: x86-64 Linux; the pages are checked for scripts, styles, a doctype, and a charset, not rendered in a browser.
- [x] 1.5 Serve the fixed pages with the response headers and Warp settings.
  - Goal: `Eselsohr.Web.Server` builds the WAI application and the Warp settings, so that every response carries the headers of the design; the `serve` command in 1.6 only starts it.
  - Scope: a middleware adding no-store, no-referrer, nosniff, `X-Robots-Tag: noindex, nofollow`, and the CSP; HEAD answers without a body; a POST whose `Content-Length` exceeds 160 KiB answers 413 before routing; a limited body reader for later routes; Warp settings for the listener, an exception-response hook rendering the error pages with the same headers, and an exception logger writing a fixed category per exception to a supplied sink.
  - Non-goals: bearer pages, form decoding, and the Store.
  - Likely files: `v2/web/Eselsohr/Web/Server.hs`, `v2/test-web/ServerTests.hs`, `v2/test-web/RawHttp.hs`.
  - Dependencies: 1.4.
  - Completion checks: Build; Test with a pattern selecting the server tests, running under `testWithApplicationSettings` with the raw-socket helper and checking every header on the deletion notice, the invalid-link page, a 413 response, a 400 response to a malformed request line, and a 500 response from an application that throws, HEAD without a body, the limited reader on chunked bodies below, at, and above the limit, and that captured operator messages never contain a bearer-shaped path sent in a malformed request line; Quality; HLS.
  - Security constraints: no response sets a cookie; no log line contains a request line, path, or header; nothing trusts Host or forwarded headers.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0, with local binding allowed in the sandbox: Build passed; Test with `-p Server` selected and passed 10 tests, and the full Test passed 135, 38, and 184 tests; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 41 files; `git diff --check` passed.
  - Deviation from the listed checks: `warp-3.4.15` closes the connection without any reply when it cannot split the request line (`BadFirstLine`), so no 400 exists for that case; the test checks that such a line with a bearer-shaped path gets no reply and no log, and a 400 with every header is checked for an oversized header block (`OverLargeHeader`), which Warp answers through the exception-response hook.
  - Unverified: x86-64 Linux; the declared-length check at exactly the limit is tested by calling the application directly, because Warp drops a connection whose large body the application leaves unread; Warp's own 413 and 431 cases (`PayloadTooLarge`, `RequestHeaderFieldsTooLarge`) are mapped but not triggered by any test.
- [x] 1.6 Add the `serve` command.
  - Goal: the executable accepts `serve` and `--version`, loads the configuration, and starts the listener; this completes slice 1 as a running server.
  - Scope: argument matching in `Main`; configuration errors on standard error with a failing exit status; one startup message naming the listener and the public origin.
  - Non-goals: `create-collection`, which task 2.1 adds; signal handling or graceful shutdown beyond Warp's defaults.
  - Likely files: `v2/app/Main.hs`, `v2/web/Eselsohr/Web/Server.hs`.
  - Dependencies: 1.3 and 1.5.
  - Completion checks: Build; Test; Version; a manual run with a temporary data directory and `curl -sI` against the deletion notice and an invalid link, recording the headers, or recording that the sandbox forbids local binding; a manual run with an unresolvable listener name and with a malformed origin, recording the failure messages; Quality; HLS.
  - Security constraints: the startup message contains no bearer, and a configuration error exits before the listener binds.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0, with local binding allowed in the sandbox: Build passed; Test passed 135, 184, and 38 tests; Version printed `eselsohr-v2 0.1.0.0`; a manual `serve` with a temporary data directory answered `curl -sI` with 200 for `/deleted` and 404 for a bearer-shaped `/b/` path, both with every security header, wrote only the startup message to standard error, and created no collection file; manual runs with an unresolvable listener name, a trailing-slash origin, a plain-HTTP public origin, and a data directory without `collections` each printed one message naming the problem and exited with status 1; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 41 files; `git diff --check` passed.
  - The executable is built with `-threaded`, because Warp's timeout manager raises an `ErrorCall` on every request under the non-threaded runtime; the HTTP tests did not catch this, because the test suites already used `-threaded`. Adding the flag did not relink the existing binary, so the executable's build directory under `dist-newstyle` had to be removed once.
  - Unverified: x86-64 Linux; an IPv6 listener and a listener name that resolves to several addresses; behaviour on SIGTERM beyond Warp's defaults.

## 2. Operator collection creation and the web boundary

- [x] 2.1 Add the bearer and schema building blocks for creation.
  - Goal: the bearer module builds a bearer from a collection identifier and a 32-byte secret, and the schema module offers its installation as a step without its own transaction; creation in 2.2 needs both, and they change existing modules, so they come first.
  - Scope: a bearer constructor that shares the hashing and rendering of `parseBearer`, and the stored hash it exposes to `sqlite-internal`; `initializeSchema` rewritten over the new installation step with unchanged behavior.
  - Non-goals: creating files, randomness, or root grants; any change to bearer parsing or lookup.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Bearer.hs`, `v2/persistence/Eselsohr/Store/SQLite/Schema.hs`, `v2/test-sqlite/BearerTests.hs`, `v2/test-sqlite/SchemaTests.hs`.
  - Dependencies: none in this slice.
  - Completion checks: Build; Test, with the existing schema tests unchanged and passing and a round-trip test that a constructed bearer renders to text that `parseBearer` accepts with the same hash, and that a secret of another length is rejected; Quality; HLS.
  - Security constraints: the constructor accepts exactly 32 secret bytes; no new export reveals a secret from a hash; the installation step refuses to run outside a transaction.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0: Build passed; Test with a pattern selecting the new cases passed 4 tests, including 500 generated round trips and the golden token and digest built from parts, and the full Test passed 135, 38, and 188 tests with every existing schema test unchanged; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 41 files; `git diff --check` passed.
  - Unverified: x86-64 Linux.
- [x] 2.2 Add the creation module.
  - Goal: `Eselsohr.Store.SQLite.Create` creates a collection with its identity, schema, and root grant and returns the owner bearer; the command in 2.3 only calls it.
  - Scope: random collection identifier, root grant identifier, and secret from `crypton`; exclusive creation of `<collection-id>.sqlite` with mode 0600; one immediate transaction for schema, identity, and a root grant with all eight permissions, whole-collection scope, no expiration, depth zero, and no petname; deletion of the file after any failure; a variant taking explicit identifiers and secret for tests; `crypton` added to `sqlite-internal`.
  - Non-goals: the command, configuration, printing, and the web component.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Create.hs`, `v2/eselsohr-v2.cabal`, `v2/test-sqlite/CreateTests.hs`, `v2/test-sqlite/Main.hs`.
  - Dependencies: 2.1.
  - Completion checks: Build; the freeze file is unchanged, because `crypton` is already pinned; Test with a pattern selecting the creation tests, on real temporary directories, checking the file mode, the identity and schema version, exactly one root grant with all eight permissions and no expiration, that the database bytes contain neither the raw secret nor its encoded form, that the returned bearer reads an empty collection through the production runners, that two creations differ in identifiers and secrets, that an existing file at the path is left unchanged, and that a failure inside the transaction leaves no file; Quality; HLS.
  - Security constraints: never follow or replace an existing path; store only the hash; error values carry no secret or path.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0: Build passed; the freeze file was unchanged, and an offline `cabal freeze` reproduced it byte for byte; Test with `-p "Collection creation"` selected and passed 7 tests, and the full Test passed 135, 38, and 195 tests; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 43 files; `git diff --check` passed.
  - Supporting changes: `Codec` exports `fromCapabilityBytes`, `Open` exports `collectionPath`, and the SQLite suite's entry module hides the latter so its own path oracle stays independent.
  - Unverified: x86-64 Linux; cancellation inside the creation transaction, whose cleanup relies on `onException` but is not exercised; a crash mid-transaction, which can leave the file and a hot journal; a failure to remove the file, which is ignored and keeps the original error; whether each invalid root grant in the failure test is rejected by the codec or by a SQL constraint, both of which happen inside the transaction.
- [x] 2.3 Add the `create-collection` command.
  - Goal: the executable creates a collection from the configuration and prints the owner URL once; this gives an operator the first usable link.
  - Scope: argument matching for `create-collection`; loading the configuration; resolving the collections directory; calling `createCollection`; printing `<public origin>/b/<bearer>` on standard output with text saying that it grants full access and cannot be shown again; errors on standard error with a failing exit status; the executable depends on `sqlite-internal`.
  - Non-goals: any web route, other management commands, or recovering a lost URL.
  - Likely files: `v2/app/Main.hs`, `v2/eselsohr-v2.cabal`.
  - Dependencies: 1.3 and 2.2.
  - Completion checks: Build; Test; Version; a manual run twice against a temporary data directory, recording that each prints one URL with the configured origin and that two files with mode 0600 appear; a manual run with a missing `collections` directory, recording the message and that nothing was created; Quality; HLS.
  - Security constraints: the URL appears once on standard output and nowhere else, including standard error and any log.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0: Build passed; Test passed 135, 38, and 195 tests; Version printed `eselsohr-v2 0.1.0.0`; two manual runs against a temporary data directory each printed the explanation and one `https://example.org/b/` URL on standard output, wrote nothing to standard error, and exited with status 0, leaving two different files with mode `-rw-------`; a manual run with a data directory lacking `collections` printed the configuration message, exited with status 1, and created nothing; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 43 files; `git diff --check` passed.
  - Unverified: x86-64 Linux; the `CollectionExists`, `CreateUnavailable`, and `CreateFault` messages, which the creation tests reach through the module but no manual run printed.
- [x] 2.4 Connect the web component to the runtime boundary.
  - Goal: the web component turns presented bearer text into a binding only through `store-runtime`, so that slice 3 can serve bearer pages without the web component reaching storage directly.
  - Scope: `Eselsohr.Store.Runtime` exports an opaque collections directory, its resolver, and `bindPresented`, which returns a binding with the host clock or nothing for text that is not a well-formed bearer; the web component depends on `store-runtime` and not on `sqlite-internal`, `direct-sqlite`, or `sqlite-simple`; `serve` resolves the collections directory at startup and stops when it cannot; bearer routes call `bindPresented` and still answer with the invalid-link page.
  - Non-goals: Store calls, bearer pages, and handlers, which arrive in slice 3.
  - Likely files: `v2/runtime/Eselsohr/Store/Runtime.hs`, `v2/web/Eselsohr/Web/Server.hs`, `v2/app/Main.hs`, `v2/eselsohr-v2.cabal`, `v2/test-web/ServerTests.hs`, `v2/test-sqlite/RuntimeTests.hs`.
  - Dependencies: 1.6 and 2.2.
  - Completion checks: Build; Test with a property that bearer routes with generated malformed bearer segments receive the invalid-link response and create no file in a real collections directory, and a runtime test that `bindPresented` accepts a created owner bearer and rejects malformed and oversized text; review of the web component's `build-depends` and imports, recording that no web module imports a `sqlite-internal` module; Quality; HLS.
  - Security constraints: the web component never names a collection file or opens a connection; a malformed bearer is rejected before any file is opened.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0, with local binding allowed in the sandbox: Build passed; the freeze file was unchanged and reproduced by an offline `cabal freeze`; Test with `-p "Bearer boundary"` selected and passed 2 web tests, including 100 generated texts, and `-p "Presented bearers"` selected and passed 3 runtime tests, and the full Test passed 135, 198, and 40 tests; `rg` found no `Eselsohr.Store.SQLite` or `Database.SQLite` import in `v2/web`, whose only storage import is `Eselsohr.Store.Runtime`, and its `build-depends` list neither `sqlite-internal`, `direct-sqlite`, nor `sqlite-simple`; a manual `serve` after `create-collection` answered 404 for the owner URL and a malformed bearer and added no file; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 43 files; `git diff --check` passed.
  - The re-exported `CollectionDirectory` of `store-runtime` serves as the opaque collections directory; the executable now depends on `store-runtime` too and resolves the directory through it for both commands.
  - Unverified: x86-64 Linux; because bearer routes make no Store call yet, the tests cannot show that a well-formed bearer is bound before a file is opened, which slice 3 exercises.

## 3. Own-grant description, bearer page, and manual add

- [x] 3.1 Add the describe-own-grant policy operation.
  - Goal: `decide` allows a `DescribeOwnGrant` operation after revalidating the acting chain, with no permission required; the protected read in 3.2 checks it.
  - Scope: the operation constructor, its case in `decide`, and the policy tests: unit cases for a grant without permissions and an expired actor, and the operation added to every operation list that the monotonicity and ancestor-domination properties enumerate.
  - Non-goals: storage, the Store interface, and pages.
  - Likely files: `v2/src/Eselsohr/Authorization.hs`, `v2/test/Authorization.hs`.
  - Dependencies: none in this slice.
  - Completion checks: Build; Test with a pattern selecting the policy tests, checking that the new operation appears in the generated cases; Quality; HLS.
  - Security constraints: the operation carries no target and reveals nothing by itself; the actor is still revalidated first.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0: Build passed; Test with `-p Authorization` selected and passed 24 tests, with `DescribeOwnGrant` in the permission table checked over all 256 permission sets and three scopes, in the rights-removal check, and in the operations of the 500-case ancestor-domination property, and the full Test passed 136, 40, and 198 tests; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 43 files; `git diff --check` passed.
  - Unverified: x86-64 Linux.
- [x] 3.2 Add the protected grant description.
  - Goal: a named, sealed read in `sqlite-internal` returns the acting grant's permissions, scope, and expiration; the runner in 3.3 calls it.
  - Scope: an authorization variant that also returns the acting grant; a description request whose seal holds no input beyond the bearer; a deferred read transaction; a result type without petname, depth, parent, or identifier.
  - Non-goals: the effect and runner, and pages.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Internal/Authority.hs`, `v2/persistence/Eselsohr/Store/SQLite/Articles.hs` or a new `Grants` module, `v2/test-sqlite/` with a new or extended test module.
  - Dependencies: 3.1.
  - Completion checks: Build; Test with a pattern selecting the description tests, covering the owner, a delegated one-article grant with an expiration, an add-only grant, a grant with a petname whose result has no petname, and unknown, expired, and revoked bearers returning `StoreDenied`, with the clock sampled once inside the transaction; Quality; HLS.
  - Security constraints: the existing `authorize` keeps its behavior; the variant exposes only the acting grant already loaded in the transaction.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0: Build passed; Test with `-p "Grant description"` selected and passed 5 tests, and the full Test passed 136, 203, and 40 tests, including every existing read and title test over the refactored `authorize`; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 45 files; `git diff --check` passed.
  - The description lives in a new `Eselsohr.Store.SQLite.Grants` module, and its result is the `GrantView` record of `Eselsohr.Store`, added here rather than in 3.3 so that the adapter does not define a second view type.
  - Unverified: x86-64 Linux; a bearer for another collection presented to this collection's file is reported as `StoreCorrupt` by the identity check, as for the existing operations, while the runtime only ever opens the bearer's own collection.
- [x] 3.3 Add the `GrantReader` effect and runner.
  - Goal: application code describes the bound grant through `describeGrant`, and the runtime can name a binding's collection for fault logs.
  - Scope: `GrantView`, `GrantReader`, and `describeGrant` in `Eselsohr.Store`; `runGrantReader` and its result translation in `Eselsohr.Store.Runtime`; an accessor for a binding's collection identifier.
  - Non-goals: pages and the web entry.
  - Likely files: `v2/src/Eselsohr/Store.hs`, `v2/runtime/Eselsohr/Store/Runtime.hs`, `v2/test/StoreInterface.hs`, `v2/test-sqlite/RuntimeTests.hs`.
  - Dependencies: 3.2.
  - Completion checks: Build; Test with patterns selecting the interface and runtime tests, covering translation of every result, a missing collection reported as `ReadDenied`, a description through the production runner with a test clock, and the external consumer check of the exports; Quality; HLS.
  - Security constraints: the accessor returns the collection identifier only, never the bearer or its hash.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0: Build passed, including the compile-only `_mayAdd` application function of the external consumer suite, which uses only `GrantReader`; Test with `-p "Store runtime"` selected and passed 23 tests, covering every opening and operation error row through `describeResult`, a description through `runGrantReader` with a test clock, `bindingCollection`, and a missing collection reported as `ReadDenied` without a file, and the full Test passed 136, 205, and 40 tests; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 45 files; `git diff --check` passed.
  - The read translation is now one function shared by `readResult` and `describeResult`.
  - Unverified: x86-64 Linux.
- [x] 3.4 Serve the bearer page.
  - Goal: `GET /b/<bearer>` renders the holder's page from the grant description and, with Read, the articles of the grant's scope; this is the first route that reaches the Store.
  - Scope: handlers whose effects include no `IOE`; the entry step running `GrantReader` and `ArticleReader` runners for a bound bearer; a pure page function listing articles newest first with escaped titles and URLs, the add form for whole-collection AddArticles, and a neutral page otherwise; mapping of denials, `Busy`, `Corrupt`, and `Unavailable` to the invalid-link page, 503 with `Retry-After: 1`, and 500 with an operator message naming the collection.
  - Non-goals: posting the add form, which 3.6 handles; edit and deletion forms, which slices 4 and 5 add.
  - Likely files: `v2/web/Eselsohr/Web/Server.hs`, `v2/web/Eselsohr/Web/Html.hs`, a new `v2/web/Eselsohr/Web/Page.hs` or similar for the pure page function, `v2/test-web/`, `v2/eselsohr-v2.cabal`.
  - Dependencies: 2.4 and 3.3.
  - Completion checks: Build; review of the handler signatures; Test with unit tests of the page function over grants with and without Read and AddArticles, whole and one-article scopes, ordering, and titles containing `<script>` and quotes, and HTTP tests with whole-collection, single-article, add-only, and delete-only bearers, two collection files with repeated article IDs, malformed, oversized, unknown, expired, and revoked bearers receiving the same response and creating no file, a held write lock giving 503, and a corrupt row giving 500 with a captured operator message containing the collection identifier and no bearer; Quality; HLS.
  - Security constraints: no page shows more than its grant permits; the page never renders the bearer except inside its own links and form actions; no operator message contains the bearer.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0, with local binding allowed in the sandbox: Build passed; `showPage` in `Eselsohr.Web.Handler` has the type `(GrantReader :> es, ArticleReader :> es) => Eff es PageOutcome`, without `IOE`; Test passed 5 pure page tests and 10 bearer page tests, which create real collections, grants, and articles and request pages through the whole application, one of them over a real listener with every header and HEAD, and the full Test passed 136, 205, and 55 tests; a manual `create-collection` followed by `serve` returned the owner page with the add form and "No articles yet." and wrote only the startup message; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 50 files; `git diff --check` passed.
  - Structure: `Eselsohr.Web.Handler` holds the effectful application function, `Eselsohr.Web.Page` the pure rendering, and `pageResult` in `Eselsohr.Web.Server` the pure mapping from outcomes to responses and operator messages; `application` now takes the operator-message sink. The web test suite gained a fixture module that writes grants and articles through `sqlite-internal`, which only the tests depend on.
  - Unverified: x86-64 Linux; the `Unavailable` fault path, whose message is produced by `pageResult` but not triggered by a test; a revocation between the description and the article read, which the handler maps to `PageDenied` but no test interleaves.
- [x] 3.5 Add the protected add operation.
  - Goal: a holder with collection-wide AddArticles adds an article through `addArticle`, storing at most one article per canonical URL.
  - Scope: the UNIQUE index on `article(url)` in schema version 1; a named add operation with a sealed request of URL and title, an `IO ArticleId` generator and the clock sampled inside an immediate transaction, `INSERT ... ON CONFLICT(url) DO NOTHING`, and no stored data in its result; `addArticle` in `ArticleWriter` with its runner and translation, the runtime passing a `crypton` generator.
  - Non-goals: the form and the receipt.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Schema.hs`, `v2/persistence/Eselsohr/Store/SQLite/Articles.hs`, `v2/persistence/Eselsohr/Store/SQLite/Codec.hs`, `v2/src/Eselsohr/Store.hs`, `v2/runtime/Eselsohr/Store/Runtime.hs`, `v2/test-sqlite/`, `v2/test/StoreInterface.hs`.
  - Dependencies: 3.3.
  - Completion checks: Build; Test with the schema test listing the new index and rejecting a duplicate URL, and SQLite tests of AddArticles inside the write transaction, a one-article grant denied, an unread article at revision zero with the sampled creation time, a repeated URL with another title leaving one unchanged article and the same result, a primary-key collision from a fixed generator returning a fault, and rollback after an exception and cancellation; Quality; HLS.
  - Security constraints: the result does not reveal whether the URL was new; the operation never fetches the URL.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0: Build passed; the freeze file was unchanged and reproduced by an offline `cabal freeze`; Test with patterns selecting the addition and URL index tests passed 8 SQLite addition tests, the schema test listing `article_url` and `one_root` and rejecting a second article with the same URL, and 2 runtime tests covering every `addResult` row and an addition through `runArticleWriter`, and the full Test passed 136, 216, and 55 tests; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 52 files; `git diff --check` passed.
  - The creation instant comes from `authorizeAt`, the authorization variant that returns the acting grant and its one clock sample, so the operation samples the clock once; it is truncated to whole microseconds, the precision that stored timestamps keep, because the host clock is finer. The sealed write step is named `writeArticle`, beside `writeTitle`. `randomUuidBytes` moved into an internal module shared by collection creation and `randomArticleId`.
  - Fixture change: the second article of the read and title tests now has its own URL, because the new index rejects two articles with one URL; 60 existing tests failed with the shared URL and pass with distinct ones.
  - Unverified: x86-64 Linux; timing differences between new and stored URLs, which are not measured.
- [x] 3.6 Add the add form and its receipt.
  - Goal: `POST /b/<bearer>/add` adds an article from the form and redirects to the page with the `added` notice, completing the manual-add flow.
  - Scope: reading the body through the limited reader, decoding `application/x-www-form-urlencoded` fields as UTF-8, validating with `mkTitle` and `parseWebUrl`, the 422 page with a message naming the field and the submitted values, the 303 redirect to `/b/<bearer>?added`, and the notice on the page.
  - Non-goals: edits, deletion, and metadata fetching.
  - Likely files: `v2/web/Eselsohr/Web/Server.hs`, the page module of 3.4, `v2/web/Eselsohr/Web/Html.hs`, `v2/test-web/`.
  - Dependencies: 3.4 and 3.5.
  - Completion checks: Build; Test with HTTP tests that an owner adds and then sees the article, that receipts for new and stored URLs are identical and show an add-only holder no title, count, details, or bearer URL with Read, that invalid and empty fields give 422 with escaped submitted values and insert nothing, that `_method` and `goto` fields are ignored, that a one-article holder's submission is denied, and that an undecodable body gives 400; Quality; HLS.
  - Security constraints: the redirect target comes from the route alone; submitted values appear only escaped and only in the submitter's own response.
  - Verified on Apple Silicon macOS with GHC 9.10.3 and Cabal 3.16.1.0, with local binding allowed in the sandbox: Build passed; Test with `-p "/Add form/ || /Bearer page/"` selected and passed 24 tests, including 6 add-form tests through the whole application and 3 new pure tests of the notice, the re-rendered values, decoding, and validation, and the full Test passed 136, 216, and 64 tests; a manual `create-collection` and `serve` answered a `curl` form POST with 303 to `/b/<bearer>?added`, whose page showed the notice and the new article, and an invalid POST with 422, writing only the startup message; fourmolu 0.20.1.0 check and HLint 3.10 reported no changes or hints; HLS loaded all 54 files; `git diff --check` passed.
  - Decisions made while implementing: the handler describes the grant before it validates the input, as in 4.1, so a grant that may not add receives the invalid-link page for valid and invalid input and never starts a write transaction; the URL is trimmed of surrounding whitespace before validation; a missing field counts as empty, the first occurrence of a repeated field wins, the content type is not checked, and a form needs a body of the declared length, which replaced the limited reader of 1.5. `Eselsohr.Web.Form` holds decoding and validation, `submitArticle` joins `showPage` in `Eselsohr.Web.Handler`, and `submitResult` joins `pageResult` as a pure response decision.
  - The check of the grant’s description came with 4.1 and was verified on x86-64 Linux with `scripts/check.sh`, including denied additions beside a writer, a corrupt article, and an expired, revoked, or unknown bearer.
  - Unverified: a browser with JavaScript disabled, which task 7.1 reviews; timing differences between receipts for new and stored URLs; a revocation between the grant description and the addition.
- [x] 3.7 Tell readers about a URL that the collection already stores.
  - Goal: a holder with ReadArticles learns that an addition was not stored and keeps the submitted title; the form of 3.6 answered with the same receipt for every holder.
  - Scope: a result of the protected addition that names the outcome only if the acting grant has ReadArticles; its counterpart in `ArticleWriter`; the 409 page with the message and the submitted values; a conflict clause that also writes for a stored URL, since the time of the response revealed one to an add-only holder.
  - Non-goals: changing the stored article, linking to it, and the collection quota.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Articles.hs`, `v2/src/Eselsohr/Store.hs`, `v2/runtime/Eselsohr/Store/Runtime.hs`, `v2/web/Eselsohr/Web/Answer.hs`, `v2/web/Eselsohr/Web/Handler.hs`, `v2/web/Eselsohr/Web/Page.hs`, `v2/test-sqlite/`, `v2/test-web/`.
  - Dependencies: 3.6 and `adopt-bluefin-capabilities`.
  - Completion checks: `scripts/check.sh` with SQLite tests of the results for grants with and without ReadArticles, and HTTP tests of the 409 for the owner, escaped submitted values, an unchanged stored article, and byte-identical receipts of an add-only holder for a new and a stored URL.
  - Security constraints: the adapter drops the outcome for a grant without ReadArticles, before the result leaves the transaction; the grant is the one that authorized the addition.
  - Verified on x86-64 Linux with GHC 9.12.5 and Cabal 3.16.1.0: `scripts/check.sh` passed with 3 new SQLite tests and 2 new web tests; through an add-only link, the faster of two responses belonged to the stored URL in 51% of the comparisons and in up to 62% with the longest titles, instead of 98% with the former conflict clause; Chromium with JavaScript disabled received the message and the submitted values.
  - Unverified: macOS; HLS, which the cloud environment doesn’t have; a revocation between the addition and reading the page again; the time of an addition on other disks and file systems.

## 4. Title and read-state edits

- [x] 4.1 Add the title edit forms.
  - Goal: `POST /b/<bearer>/title` changes a title through the existing protected operation and redirects to the page; it comes first because the read-state form reuses its responses to rejected edits.
  - Scope: a title form per listed article for grants with ReadArticles and ChangeTitles, decoding of the article identifier, revision, and title, the 303 redirect to `/b/<bearer>`, and the 422, 409, and 400 responses of `design.md`.
  - Non-goals: the read state, deletion, and changes to the protected title change.
  - Likely files: `v2/web/Eselsohr/Web/Form.hs`, `v2/web/Eselsohr/Web/Handler.hs`, `v2/web/Eselsohr/Web/Page.hs`, `v2/web/Eselsohr/Web/Server.hs`, `v2/test-web/`.
  - Dependencies: 3.6.
  - Completion checks: `scripts/check.sh` with HTTP tests of missing Read, missing ChangeTitles, stale forms, matching no-ops, invalid titles, `_method` and `goto` fields, other articles and collections, missing articles, and malformed input.
  - Security constraints: a rejected edit appears only on the page of a grant that may change that title; every other grant receives the invalid-link page before a write transaction starts.
  - Verified on x86-64 Linux with GHC 9.10.3 and Cabal 3.16.1.0: `scripts/check.sh` passed, with 14 new HTTP tests and 4 new pure tests in the web suite; Chromium with JavaScript disabled changed a title, received the conflict page for a stale form, and replaced the title by submitting that page again.
  - The HTTP tests live in `BearerPageTests` for now, because `add-native-ci` was changing the manifests at the same time.
  - Build, Test, and Version passed on Apple Silicon macOS afterward, in [run 51695075813](https://github.com/mkoppmann/eselsohr/actions/runs/51695075813).
  - Unverified: HLS, which the cloud environment doesn’t have; a revocation between the grant description, the edit, and reading the page again.
- [x] 4.2 Add the read-state edit.
  - Goal: a holder with ReadArticles and ChangeReadState marks an article read or unread through a protected operation and a form.
  - Scope: a named operation with a sealed request of article identifier, state, and expected revision; the matching function of `ArticleWriter` and its result translation; a form per listed article that offers the opposite state; `POST /b/<bearer>/state` with the redirect and the responses of `design.md`.
  - Non-goals: deletion.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Articles.hs`, `v2/src/Eselsohr/Store.hs`, `v2/runtime/Eselsohr/Store/Runtime.hs`, the web modules of 4.1 and `v2/web/Eselsohr/Web/Answer.hs`, `v2/test-sqlite/`, `v2/test-web/`.
  - Dependencies: 4.1 and `adopt-bluefin-capabilities`.
  - Completion checks: `scripts/check.sh` with SQLite tests of Read plus ChangeReadState, revision comparison and increment, exhaustion, and rollback after an update, and the HTTP cases of 4.1.
  - Security constraints: the write takes its target, state, and revision only from the sealed request; the disclosure rule of 4.1 applies.
  - Verified on x86-64 Linux with GHC 9.12.5 and Cabal 3.16.1.0: `scripts/check.sh` passed with 14 new SQLite tests and 17 new web tests, some of which now also cover a grant that expires during a title edit; Chromium with JavaScript disabled marked articles read and unread and received the conflict page for a stale form.
  - The SQLite tests live in `TitleTests` and the HTTP tests in `BearerPageTests` for now, because the move to a newer GHC was changing the manifests at the same time.
  - Unverified: macOS; HLS, which the cloud environment doesn’t have.

## 5. Article deletion

- [x] 5.1 Delete a single article.
  - Goal: a holder with DeleteArticles deletes an article through a protected operation and a form, also without being able to read it.
  - Scope: a named operation whose sealed request holds only the article identifier; the matching function of `ArticleWriter`, whose failures are translated like those of an addition; a form per listed article, and one without title or URL for a grant that may delete but not read its one article; `POST /b/<bearer>/delete` with the redirect to the page or to the deletion notice.
  - Non-goals: deleting a collection, undoing a deletion, and a confirmation, which `add-page-design` adds.
  - Likely files: those of 4.2 except `v2/test-sqlite/TitleTests.hs`, and `v2/test-sqlite/AddTests.hs`.
  - Dependencies: 4.2; the manifests stay unchanged, because another change owns them.
  - Completion checks: `scripts/check.sh` with SQLite tests of DeleteArticles inside the write transaction, the cascade to scoped grants and their descendants, a missing article, and rollback after a deletion, and HTTP tests of deletion without Read, missing DeleteArticles, other articles and collections, already deleted articles, `_method` and `goto` fields, malformed input, and faults.
  - Security constraints: the outcome of a deletion has no place for an article, and is the same for a stored and a missing one; a grant that may not delete the article receives the invalid-link page before a write transaction starts.
  - Verified on x86-64 Linux with GHC 9.12.5 and Cabal 3.16.1.0: `scripts/check.sh` passed with 14 new SQLite tests and 16 new web tests; Chromium with JavaScript disabled deleted an article of the owner, and one through a link that may only delete it, which ended at the deletion notice and no longer worked afterward.
  - The SQLite tests live in `AddTests` and the HTTP tests in `BearerPageTests` for now, because another change was changing the manifests at the same time.
  - Unverified: macOS; HLS, which the cloud environment doesn’t have; differences in timing between a stored and a missing article.

## 6. Response and leakage tests

- [x] 6.1 Test that links stay secret and that request headers decide nothing.
  - Goal: one table of requests covers the served routes of a bearer, and the tests make them fail for each reason that a route can meet; it comes before the remaining routes, which then only add their requests.
  - Scope: the reply and all output on standard error for denied bearers, unknown paths and methods, rejected bodies, storage faults before and inside a route, an exception whose text contains the bearer URL, and requests that Warp rejects; the same reply and effect with a foreign Host, forwarded headers, a null or foreign Origin, and a valid bearer in a cookie or an Authorization header; no cookie in any response; `serve` with its startup message; no HTTP/2.
  - Non-goals: routes that aren’t served yet, access logs of a proxy, and timing.
  - Likely files: `v2/web/Eselsohr/Web/Server.hs`, `v2/test-web/ServerTests.hs`, `v2/test-web/RawHttp.hs`, `v2/test-web/WebFixtures.hs`.
  - Dependencies: 4.1; the manifests stay unchanged, because another change owns them.
  - Completion checks: `scripts/check.sh`, and deliberate mistakes that each make a test fail, among them a logged exception text, an access log, Warp’s default exception hook, a cookie, a redirect to the forwarded host, a check of the Origin header, and a bearer taken from a cookie.
  - Security constraints: the tests read standard error itself instead of only the sink for operator messages, since Warp can write there as well.
  - Verified on x86-64 Linux with GHC 9.10.3 and Cabal 3.16.1.0: `scripts/check.sh` passed with 106, 139, and 226 tests, no served route leaked a bearer, and all deliberate mistakes above made a test fail.
    The tests of an unsplittable request line, an oversized header block, and an uncaught exception moved into the new ones, with the same expectations.
  - No response contains an absolute link to Eselsohr yet; the only one is the owner URL that `create-collection` prints from the configured origin, without a request.
  - Unverified: standard output, which the test runner uses itself; slow requests and Warp’s timeouts, which were only tried by hand.

## 7. Review

- [x] 7.1 Review the change with fresh eyes.
  - Goal: the delta specs, the design, the code, and the tests agree, and a real owner completes the flow of adding, editing, and deleting with HTML forms and JavaScript disabled.
  - Scope: the executable with a temporary data directory, and Chromium as an owner in two tabs, a contributor who may only add, an editor of one article, and a holder who may only delete one article; every scenario of the delta specs against the tests; fixes of what this finds.
  - Non-goals: the look of the page, long lists, and a test that runs the executable.
  - Completion checks: `scripts/check.sh`; Offline; HLS; the macOS workflow.
  - Verified on x86-64 Linux with GHC 9.12.5 and Cabal 3.16.1.0: `scripts/check.sh` and Offline passed with 139, 259, and 148 tests, and HLS typechecked every file.
    The macOS workflow passed with the new Warp, before the other fixes, which don’t depend on the platform.
    In Chromium, a title with markup and an international URL stayed text, and submissions with an invalid value, a stored URL, a stale title, or a stale read state kept what was typed and could be corrected on the page they led to.
    No page requested anything besides pages, and the server wrote only its startup message.
    An unresolvable listener and one in use stopped `serve` with a message and status 1.
  - Fixed: Warp 3.4.15 could take the end of one request for the start of the next one on a connection that a proxy shares; the address that a browser keeps after a rejected submission led to the invalid-link page; `create-collection` reported success when it couldn’t print the owner URL; no test took its requests from the rendered forms or noticed an add form without POST, and two scenarios of the web-interface spec had no test.
  - Unverified: an IPv6 listener, because the cloud environment has no IPv6; Firefox and Safari; `v2/app/Main.hs` beyond these manual runs, because no test starts the executable.
- [x] 7.2 Sync the specs and archive the change.
  - Scope: the Purpose sections of `application-store` and `protected-article-operations`, which named only reads and title changes, and the status and the order of the changes in `AGENTS.md`.
  - Completion checks: `openspec validate --all --strict`; the relative links of the archived change.
