# Tasks

Automatic fetching stayed off until 6.2, so no earlier task gave the web component of the running server the handler that fetches.

## 1. Address and redirect policy

- [x] 1.1 Decide which addresses are public.
  - Goal: one pure function decides about every address, so that the handler can’t connect to one that it hasn’t checked; this comes first, because everything else in this change relies on it.
  - Scope: an address type for IPv4 and IPv6; the blocks of `design.md`; a function from the addresses of the server and the answer of a resolver to a nonempty list of checked addresses, which rejects an empty answer and one with any address that isn’t public, belongs to the server, or is in its IPv6 `/64`; a checked address whose constructor is private.
  - Non-goals: parsing addresses, resolving names, finding the addresses of the server, and conversions from and to the types of `network`, which belong to 2.2.
  - Likely files: `v2/src/Eselsohr/Fetch/Address.hs` and `v2/test/FetchAddresses.hs`, both new.
  - Dependencies: none.
  - Completion checks: `scripts/check.sh` with tests of the first and last address of each block and their neighbors outside of it, against a list of ranges that the tests state on their own; property tests that the decision about generated addresses agrees with these ranges, that every IPv4 address in a mapped, compatible, 6to4, Teredo, or NAT64 address is rejected, and that an answer is accepted exactly if it isn’t empty and each of its addresses is public and none of the server; the metadata addresses of the large cloud platforms.
    By hand, a comparison with two other implementations on many addresses, a part of them around the boundaries of the blocks, with an explanation for each difference.
  - Security constraints: an address of a kind that nobody thought of is rejected for IPv6, and the reviewer compares the table for IPv4 with the registry.
  - Execution: no new dependency; a second reviewer tries to find an address that is accepted but reaches an internal host.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.
    For three million generated addresses, the decision agreed with the prefixes that the Go module `code.dny.dev/ssrf` 0.3.0 takes from the registries of IANA, and it accepted no address that the module `ipaddress` of Python 3.13.18 calls private, reserved, or multicast.
    It refuses more than they do: both accept the address of Azure, and Python also the blocks that the registries call globally reachable and some outside of `2000::/3`.
  - Unverified: the registries themselves, which this environment can’t open.
- [x] 1.2 Decide which URLs are visited.
  - Goal: redirects can’t lead to a URL that the first request would have refused, and they end.
  - Scope: a visit with its current URL, the redirects that are left, and the host of the public origin; its start with a `WebUrl`; the next visit from a `Location` header; the resolution of a relative reference against a `WebUrl` in `Eselsohr.WebUrl`; the limit from the open decision `fetch-limits`.
  - Non-goals: which status codes redirect, and which address a host has.
  - Likely files: `v2/src/Eselsohr/Fetch/Visit.hs` and `v2/test/FetchVisits.hs`, both new, `v2/src/Eselsohr/WebUrl.hs`, `v2/test/Values.hs`.
  - Dependencies: none.
  - Completion checks: `scripts/check.sh` with tests of the limit on both sides, of absolute, relative, scheme-relative, and empty references with dot segments, queries, and fragments, of references with another scheme, another port, userinfo, controls, backslashes, invalid UTF-8, and more than the maximum length, and of the host of Eselsohr in the first URL and in a redirect, also in other letter case, with percent encoding, and with a trailing dot; a property test that every resolved reference is a `WebUrl` that parses to itself.
  - Security constraints: a visit can only be made by these two functions, so that no caller skips the check of the host; a public origin given instead of its host is an error and doesn’t disable this check.
  - Execution: no new dependency; a second reviewer tries to reach a refused URL through a redirect.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.

## 2. Address-pinned connector

- [x] 2.1 Update `crypton` to version 2.
  - Goal: the TLS library can be added, whose supported versions need it; a task of its own, because it changes the random generator of the bearer secrets.
  - Scope: the pins and bounds; the removal of the flag `support_rdrand` from `cabal-v2.project` and of its test, because version 2.3 no longer has it; `getEntropy` instead of `getRandomBytes`; `scripts/update-nix.sh`.
  - Non-goals: `tls` itself.
  - Likely files: `v2/eselsohr-v2.cabal`, `cabal-v2.project`, `cabal-v2.project.freeze`, `nix/`, `v2/test-sqlite/CreateTests.hs`, and the specs that mention the flag.
  - Dependencies: none.
  - Completion checks: `scripts/check.sh`, `scripts/check-advisories.sh`, `nix flake check`, and `scripts/pull-request.sh macos`; the source of the new version shows that the bytes of a secret come from the operating system only.
  - Security constraints: owner secrets keep coming from the generator of the operating system.
  - Execution: no other open pull request may change the pins.
  - Verified on x86-64 Linux: `scripts/check.sh` passed, and so did `scripts/check-advisories.sh`, also with the pins that the solver adds for `http-client` and `tls`.
    A trace of `create-collection` contained the secret of the printed URL as the result of a single `getrandom`.
    The package that Nix builds passed its tests and showed the same trace.
  - Unverified: a trace on macOS, where only the tests ran.
- [x] 2.2 Connect to checked addresses only.
  - Goal: a TCP or TLS connection to a public website, and to nothing else; before HTTP, because this is the part that keeps requests away from internal hosts.
  - Scope: a private library with the handler; the three actions of `design.md` that resolve a host, name the addresses of the server, and open a TCP connection, and their versions for the operating system; the conversion between addresses and those of `network`, and the removal of the brackets around a literal IPv6 address; TLS with SNI and verification; the trusted certificates from the executable; waits that a time limit can end, also the one for a lookup, and the count of lookups that are still running; the entries in `v2/.hlint.yaml` and `hie.yaml`; the pins of the libraries from the open decision `fetch-libraries`.
  - Non-goals: HTTP, and reuse of connections.
  - Likely files: `v2/fetch/Eselsohr/Fetch/Network.hs` and `Connect.hs`, a new test suite `v2/test-fetch/`, `v2/eselsohr-v2.cabal`, the pins, `nix/`, `hie.yaml`, `v2/.hlint.yaml`.
  - Dependencies: 1.1 and 2.1.
  - Completion checks: `scripts/check.sh` with the following tests; HLS, `scripts/check-advisories.sh`, `nix flake check`, whose sandbox has no network, and `scripts/pull-request.sh macos`.
    - The hosts `localhost`, `127.0.0.1`, `127.1`, `2130706433`, `[::1]`, `[::ffff:127.0.0.1]`, and `0.0.0.0` with the actions of the operating system: each one is refused as a destination, and no connection is attempted.
      A public IPv6 literal gets past this check in the same setup, and the real connecting action reaches a listener, so that the tests can’t pass because something else fails.
    - An answer that changes after the first lookup, one with a public and a private address, an address of the server, and one in its `/64`.
    - The real action for the addresses of the server, on an address of an interface and by hand on a second one of the same interface; a public origin that can’t be resolved, and an answer whose IPv6 addresses have no route.
    - Certificates for another name, from an unknown authority, and expired, a host name with a dot at its end, and an address with a certificate.
    - A lookup, a connection, and a TLS handshake that never end, and a cancellation during each of them, with the number of open descriptors afterward.
  - Security constraints: the action that opens a connection accepts only a checked address, and nothing else in the libraries can open one; no failure contains the URL.
  - Execution: no other open pull request may change the pins; a second reviewer tries to make the handler connect to a local listener.
  - Verified on x86-64 Linux: `scripts/check.sh`, `scripts/check-advisories.sh`, HLS, and `nix build` of the checks `package` and `generated` passed.
    On macOS: `scripts/pull-request.sh macos` passed.
    By hand, in two virtual machines without other networks, a small program used the handler with the actions of the operating system, beside a website and a name server for its names.
    It reached the website through IPv4, IPv6, and TLS, also under a unit that allows only the address families of the NixOS module, and it skipped an address without an answer.
    It refused both addresses of the interface, its IPv6 address, a neighbor in its `/64`, the address of the public origin, local addresses by name and in unusual notations, and mixed answers.
    A name that led to the website first and to a local address afterward was refused in the second fetch.
    The listener on the server, which a connection without the handler reached, recorded no other connection.
    With `net.ipv4.ip_nonlocal_bind`, every fetch from a website with an IPv4 address failed.
  - Unverified: a second address of an interface on macOS.
- [x] 2.3 Request a URL and follow its redirects.
  - Goal: the response headers of the last visited URL, with every redirect checked like the first URL.
  - Scope: a GET request over a connection of 2.2 with the headers of `design.md`; the status codes that redirect; the loop over the visits of 1.2; the limits before the body from the open decision `fetch-limits`, counted at the socket; the failures of a fetch.
  - Non-goals: the body, its limits, and the total time, which are slice 3; the capability `PublicWeb`, whose only operation returns the title and therefore belongs to 3.2; and the pages.
  - Likely files: `v2/fetch/Eselsohr/Fetch/Http.hs`, `v2/test-fetch/`, and `v2/src/Eselsohr/WebUrl.hs` for the target of a request.
  - Dependencies: 1.2 and 2.2.
  - Completion checks: `scripts/check.sh` with tests against local servers behind the replaced actions: a redirect to a private address, to a name that resolves to one, to another scheme, and to the host of Eselsohr, a relative redirect, five and six redirects, a response at and above each limit, also with TLS, the exact headers of each request, and an environment with proxy variables, which change nothing; `scripts/pull-request.sh macos`.
  - Security constraints: the library follows no redirect by itself, uses no proxy, keeps no connection open, and stores no cookies; a fetch starts one visit and always continues with the latest one, since only this ends the redirects.
  - Execution: no change to the pins; a second reviewer tries to reach a local listener through redirects.
  - Verified on x86-64 Linux: `scripts/check.sh` and HLS passed.
    On macOS: `scripts/pull-request.sh macos` passed.
    By hand, in the virtual machines of 2.2, a website redirected to each kind of address that 2.2 tried, to a literal IPv6 address, to the host of Eselsohr, and to another scheme.
    Every redirect that leads back to the server or to a private address was refused, the listener on the server recorded no connection from the handler, and redirects to the website itself were followed.
  - Unverified: a website that wasn’t written for these tests.

## 3. Bounded responses and parser

- [x] 3.1 Return the beginning of a page within the limits.
  - Goal: a website can neither hold up a fetch nor fill the memory, and only pages are read; before the title, because the search for it relies on a limited input.
  - Scope: the total time; the limit of the body, counted at the socket like the one before it; a limit for the memory of a fetch; the status and the types of a page; no compression; one function that runs a whole fetch and returns the bytes of the page or a failure.
  - Non-goals: the title, the capability, and the number of fetches at once, which is part of 5.1.
  - Likely files: `v2/fetch/Eselsohr/Fetch/Http.hs`, `v2/test-fetch/HttpTests.hs`.
  - Dependencies: 2.3, and the open decision `fetch-limits`.
  - Completion checks: `scripts/check.sh` with tests against local servers: a lookup, a connection, a handshake, headers, redirects, and a body that take too long, each with the time until the failure and the number of open descriptors afterward; a cancellation at each stage of a response; an endless body with and without a length, in chunks, and over TLS; endless trailers; a body and a certificate that need much memory within the other limits; an interrupted body of each kind; a compressed body; other statuses and types, and a missing type; `scripts/pull-request.sh macos`.
  - Security constraints: no limit depends on how a library counts; the function doesn’t return the response, whose body would end with the connection.
  - Execution: no change to the pins; a second reviewer tries to exceed the time and the memory of a fetch.
  - Verified on x86-64 Linux: `scripts/check.sh` and HLS passed.
    On macOS: `scripts/pull-request.sh macos` passed.
    By hand, in the virtual machines of 2.2, the handler returned the pages of the website, and refused the same destinations as before.
    A website that the reviewer wrote to use as much memory as possible made the fetch fail, and the process never held more than 41 MiB.
  - Unverified: pages of real websites through the handler, since the sessions reach them only through a proxy.
- [x] 3.2 Find the title of a page.
  - Goal: application code gets a title for a URL and nothing else.
  - Scope: a pure search for the title in the bytes of a page; the capability `PublicWeb` with its only operation, and its handler.
  - Non-goals: the pages of Eselsohr and the executable, and a title for a page that has none.
  - Likely files: `v2/src/Eselsohr/Fetch/Title.hs` and `v2/test/FetchTitles.hs`, both new, `v2/src/Eselsohr/Fetch.hs`, also new, `v2/fetch/Eselsohr/Fetch/Http.hs`, `v2/test-fetch/`.
  - Dependencies: 3.1.
  - Completion checks: `scripts/check.sh` with tests of titles in comments, attributes, scripts, and images; of tags in any form that HTML allows; of unfinished pages; of references to characters, valid and invalid; of other encodings; of titles that the rules for articles refuse; of long pages made to slow the search down; and of a page that names images, scripts, and stylesheets, for which no request arrives.
    By hand, a comparison with the title that Chromium shows for generated pages, with an explanation for each kind of difference, and the titles of some real pages.
  - Security constraints: the search takes time and memory in proportion to the page; the capability returns no reason for a missing title.
  - Execution: no new dependency; a second reviewer tries to slow the search down and to get a text past the rules for titles.
  - Verified on x86-64 Linux: `scripts/check.sh` and HLS passed.
    On macOS: `scripts/pull-request.sh macos` passed.
    By hand, Chromium showed the same title for 20,000 generated pages with titles in comments, attributes, scripts, images, and templates.
    For 945 of 20,000 pages from random parts of HTML it showed another one, since it repairs mistakes and knows elements such as `plaintext`, `frameset`, `select`, and `math`.
    The search found the title of the front page of each of 17 public websites.
  - Unverified: a page of a website in the languages whose sites often use other encodings.

## 4. Preauthorization and final reauthorization

- [x] 4.1 Preview an addition.
  - Goal: the check of the permission and the quota that comes before a fetch; a task of its own, because it is a protected operation, while the next one only calls such operations.
  - Scope: a protected operation in the adapter that takes a URL and returns what an addition would return now, its counterparts in `Eselsohr.Store` and the runtime, and the deltas for `application-store` and `protected-article-operations`.
  - Non-goals: a change of the addition itself or of the operation policy, and a permit that the addition accepts instead of its own checks.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Articles.hs`, `v2/src/Eselsohr/Store.hs`, `v2/runtime/Eselsohr/Store/Runtime.hs`, `v2/test-sqlite/AddTests.hs`, `v2/test-sqlite/RuntimeTests.hs`.
  - Dependencies: none.
  - Completion checks: `scripts/check.sh` with SQLite tests that the operation returns what the addition after it returns, for every set of permissions that contains AddArticles, a new and a stored URL, and a full collection and one with a free place; that it writes nothing; that expired, revoked, and one-article grants and those without AddArticles are denied before the articles are counted; and that its statements for a grant without ReadArticles are the same for a new and a stored URL.
  - Security constraints: a grant without ReadArticles learns nothing about a stored URL, neither from the result nor from the statements that run; the result is information and not an authorization.
  - Execution: no change to the schema; a second reviewer tries to learn from it what an addition doesn’t tell.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.
    By hand, 1,500 previews each of a new and a stored URL took the same time without ReadArticles, in collections of 1,000 and of 5,000 articles.
    A loop of previews in eight threads delayed the additions of the owner about as much as one of grant descriptions, which need no permission.
- [x] 4.2 Add an article with the title of its page.
  - Goal: no unauthorized request reaches the network, and no authority that ended during a fetch stores an article.
  - Scope: one application function that previews the addition, fetches the title, and adds the article, with the capability to write articles and `PublicWeb` as its only authority.
  - Non-goals: the form, the title that a holder enters, and what follows if there is no title, which are part of 5.2.
  - Likely files: `v2/src/Eselsohr/Fetch/Addition.hs` and `v2/test-sqlite/FetchedAdditionTests.hs`, both new.
  - Dependencies: 4.1 and 3.2.
  - Completion checks: `scripts/check.sh` with tests over real databases, in which a replaced `PublicWeb` records each requested URL and can act while the fetch runs.
    - No request for an unknown, an expired, and a revoked bearer, for a one-article grant, for all permissions except AddArticles and for each of them alone, for a full collection, for one that is busy or corrupt, and for a stored URL from a holder with ReadArticles.
    - One request for a stored URL from every other holder, with the same result as for a new one.
    - During the fetch, the revocation of the presented grant and of an ancestor, the expiration, the deletion of the collection, an addition that takes the last free place, one that stores the same URL, and an exclusive lock, which SQLite grants only while no other transaction is in progress; each compared with the same addition without this event.
    - A page without a title, an exception, and a cancellation during the fetch, after which nothing is stored.
  - Security constraints: no transaction is open during the fetch, and the addition afterward checks everything again.
  - Execution: no new dependency; a second reviewer tries to get a request or an article without the permission.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.
    By hand, 24 additions that had all received their title competed with the revocation of their link or of the one above it, 80 times, and none stored an article after it.
    With the real handler and local websites, a cancellation during the TLS handshake, before the headers, and within the body stored nothing and left no descriptor open.
    After the file of the collection had been removed, damaged, or locked during a fetch, the addition ended with a denial or a fault, and the next one caused no request.
  - Unverified: a revocation by another process, and an almost full disk.

## 5. Additions without a title

- [x] 5.1 Run at most eight fetches at once.
  - Goal: a burst of additions can’t take all memory or connections of the server; this comes before the form, because the form makes fetches reachable.
  - Scope: a count of the running fetches beside the one of the lookups, and a failure for a further one.
  - Non-goals: a limit for each link or client, and waiting for a free place.
  - Likely files: `v2/fetch/Eselsohr/Fetch/Connect.hs`, `v2/fetch/Eselsohr/Fetch/Http.hs`, `v2/test-fetch/HttpTests.hs`.
  - Dependencies: 3.2, and the open decision `fetch-limits`.
  - Completion checks: `scripts/check.sh` with a burst of twenty fetches, of which eight connect and the others fail before one of these ends; a fetch that succeeds after eight others have been cancelled, have failed, or have exceeded their memory; `scripts/pull-request.sh macos`.
  - Security constraints: every end of a fetch frees its place, also a cancellation, and the count doesn’t mask the fetch, whose limits arrive as asynchronous exceptions.
  - Execution: no change to the pins; a second reviewer tries to run more fetches at once or to lose a place.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.
    On macOS: `scripts/pull-request.sh macos` passed.
- [x] 5.2 Add an article without a title.
  - Goal: a holder only has to submit a URL.
  - Scope: the host as the title of an article whose page has none; the decision between an entered and a fetched title; the handler of `PublicWeb`, or none, from the caller of the server, which makes the capability of each request from it; the field for the title, its text, and its messages.
    Only the submission of the add form receives the capability, and the pages learn as a plain value that a title is optional.
  - Non-goals: the handler in the executable, which stays without it until 6.2, a title for edits, whose field stays required, and a notice about a title that wasn’t found.
  - Likely files: `v2/src/Eselsohr/Article.hs`, `v2/src/Eselsohr/Fetch/Addition.hs`, `v2/web/Eselsohr/Web/Form.hs`, `Handler.hs`, `Page.hs`, `Answer.hs`, and `Server.hs`, `v2/app/Main.hs`, `v2/test/Values.hs`, `v2/test-sqlite/FetchedAdditionTests.hs`, `v2/test-web/`.
  - Dependencies: 5.1, 4.2, the form for title and tags of `add-tags-and-search`, which changes the same modules, and the open decision `missing-title`.
  - Completion checks: `scripts/check.sh` with a property that the host of every URL is a valid title; SQLite tests that a revocation and an expiration during a fetch without a result store nothing; HTTP tests of an empty and an invisible title, a page with and without a title, an entered title, which causes no request, an invalid URL, a stored one, and a full collection, for a holder with and without ReadArticles; a comparison of the response for a page with a title, one without a title, and a stored URL for a holder without ReadArticles; a burst of additions whose articles are all stored; the same pages and responses as before without the capability; screenshots on a phone and a desktop.
    By hand, a server with the real handler and local websites in a browser without JavaScript, at 320 pixels, with a keyboard, and with a screen reader.
  - Security constraints: nobody without the permission to add causes a request, and the response reveals neither to a holder without ReadArticles that a URL is stored nor to any holder why a page has no title, except by its time.
  - Execution: no change to the pins or the cabal file; a second reviewer tries to get a request, an article, or a difference between responses that these constraints exclude.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.
    By hand, an executable with the real handler added articles from local websites in Chromium without JavaScript: a page with a title, one behind a redirect, one without a title, an image, an unknown host, a site that didn’t answer, and two forbidden destinations.
    Of twenty additions at once from sites that didn’t answer, eight took five seconds, and all twenty were stored, like twenty from sites that answered at once.
    The form fits 320 pixels and works with the keyboard alone, axe-core found nothing, and Orca read the text about an empty title at its field in Firefox and WebKitGTK.
    The pull request contains screenshots of a phone and a desktop.
  - Unverified: a real phone, and pages of real websites, since the sessions reach them only through a proxy.

## 6. Exit review

- [x] 6.1 Review the real forbidden-destination, redirect, rebinding, size, timeout, and cancellation tests before enabling automatic fetching, make the test of 2.2 in virtual machines a check of the flake, compare the blocks of 1.1 with the current registries, and keep manual bookmarking if any fails; verified by Build, Test, Quality, HLS, Specs, and Diff checks.
  - Verified on x86-64 Linux: `scripts/check.sh` and the new check of the flake passed, on macOS `scripts/pull-request.sh macos`, and nothing that was found speaks against enabling the fetch.
    HLS loaded every changed module without an error.
    The check adds articles through HTTP to a server with the module, whose service differs from the one of 6.2 only in its executable and in variables that name a proxy, which must have no effect.
    It fails if the handler doesn’t recognize the addresses of the server.
    A second reviewer attacked a running server that fetches from hostile local websites, for example with bursts of additions, clients that disconnect, exhausted descriptors, and changes of the collection during a fetch.
    This showed that a website could move a part of the fetch out of its memory limit, which is fixed.
    By hand, 300,000 fetches before this fix and 100,000 after it from a local website that sent random responses, changed TLS handshakes, changed certificates with a valid signature, or something else than TLS all ended within the time limit with a page or an expected failure, and left no descriptor open.
    The policy refuses the first, the last, and 200 random addresses of each of the 51 blocks of the IANA registries for special-purpose addresses, in their copies in version 0.20261214.0 of Boulder, the software of Let’s Encrypt, because the sessions can’t reach the registries themselves.
  - Unverified: websites of the real web, which the sessions only reach through a proxy, and the check of the flake on ARM and macOS.
- [x] 6.2 Enable automatic fetching: the executable reads the certificates of the system with `crypton-x509-system`, takes the host of Eselsohr from the public origin, reports one that `parseOwnHost` refuses at the start, and passes the handler to the web component; the check of 6.1 runs this executable, without `nix/test-fetch/Server.hs`; the README says that no title is fetched if the server can’t resolve the public origin; the container image of `add-nix-flake` contains the certificates of the trusted authorities; verified by a fetch under the NixOS module and one from a container.
  - Verified on x86-64 Linux: `scripts/check.sh`, `scripts/check-advisories.sh`, `nix/test-image.sh`, and the check of 6.1 passed, the last one with the unchanged service of the NixOS module and the executable of the package.
    On macOS: `scripts/pull-request.sh macos` passed, whose tests of the executable contain a server with and one without certificates.
    On the runners of GitHub for x86-64 and ARM, the container found the titles of 18 public websites, one of them behind a redirect from `http` to `https`, and none of four websites with a certificate that is expired, for another name, self-signed, or from an unknown authority.
  - Unverified: public websites through IPv6, which the runner doesn’t have, and the certificates that macOS trusts.
- [x] 6.3 Sync the specs, whose purpose of `article-management` only speaks of adding manually, archive the change, and update the status in `AGENTS.md`.
