# Design

## Context

The legacy [README](../../../README.md) says Eselsohr is distributed as a single binary without other dependencies, yet it also requires a static resources directory.
The legacy [Dockerfile](../../../Dockerfile) copies shared libraries and static assets next to the executable.
The README's deployment path `dist` also differs from the actual [contrib](../../../contrib/systemd/eselsohr.service) directory.
Preserve the README's understated writing style, not these stale assertions.

The legacy systemd unit shows useful security intent: a private state directory, a restrictive umask, and privilege restrictions such as a read-only system, no new privileges, and an empty capability bounding set.
Its compatibility with the replacement still needs testing.
The legacy [server](../../../src/Lib/Ui/Server.hs) trusts a forwarded client-IP header without a configured trusted-proxy boundary, and HTTPS and HSTS behavior needs an explicit proxy contract; see [AddHsts](../../../src/Network/Wai/Middleware/AddHsts.hs).
[Config](../../../src/Config.hs) silently falls back for several malformed values, clears the entire process environment, and confuses file and directory paths.

Under D4 the replacement compiles SQLite into the executable; Linux `ldd` and macOS `otool -L` of the SQLite test executable list no SQLite shared library.
Collections live in the data directory as `data/collections/<collection-id>.sqlite`, and initial deployment supports one application process per data directory.

## Goals / Non-Goals

**Goals:**

- A small deployment whose writable state, logging, restart, shutdown, and restore behavior are checked, not assumed.
- Documentation that names the actual runtime requirements.

**Non-Goals:**

- Choosing configuration names or formats, which belong to `add-manual-bookmark-web` and `add-link-sharing-and-owner-lifecycle`.
- Application-level bearer redaction, which the web interface owns; this change applies the same contract to the proxy.

## Decisions

### One executable, private state, and a reverse proxy

Prefer one executable, one configuration mechanism, a private data directory, and a reverse proxy where appropriate.
Deployment starts with one non-root process, a loopback listener behind a configured TLS proxy, private writable state, and bounded graceful shutdown.
Construct absolute links from the configured canonical public origin, not from untrusted Host or forwarded headers.
HTTPS is mandatory for deployed bearer URLs; localhost development is distinct.

| Existing mechanism | Classification | Reason |
| --- | --- | --- |
| Deployment | SIMPLIFY | Retain non-root/private-state intent, validate one executable and explicit operational dependencies. |

### Actual runtime requirements

State the actual runtime libraries and CA-certificate requirements instead of claiming a dependency-free binary.
The restricted fetcher's TLS verification needs trusted CA certificates.
There is no directory for static files, since the pages contain their stylesheet; see [add-page-design](../archive/2026-12-25-add-page-design/design.md).

### Service definition and filesystem permissions

Keep the legacy unit's intent, a private state directory, restrictive umask, and privilege restrictions, and test each setting against the replacement rather than copying it.
The data directory and its writers are trusted; the application is not a sandbox against hostile filesystem replacement.

### Form lengths and compression

The application answers a chunked form with 411, so the proxy has to pass on the `Content-Length` of a form.
It speaks no HTTP/2, so the proxy has to use HTTP/1.1 toward it.
The proxy must not compress pages, because the length of a compressed page could reveal parts of its bearer; see [add-page-design](../archive/2026-12-25-add-page-design/design.md).

### Proxy logs

Do not put bearer URLs in logs, analytics, exception messages, or outbound metadata requests.
Proxy access logs need the same redaction contract, and they leave out the query, which contains the tag and the text that limit a list.

### Graceful shutdown

Shutdown is bounded and lets asynchronous cancellation unwind bracketed resources, so open transactions roll back and connections close.
It has to work with SIGTERM also for the first process of a container, for which Linux ignores this signal as long as the process doesn’t handle it.
The image of `add-nix-flake` then no longer needs its own stop signal.

### Nix

The Nix flake, the NixOS module, and the container image belong to [add-nix-flake](../add-nix-flake/design.md), whose module contains tested restrictions for the service.

### Optional release binaries

The legacy README points to CI artifacts for binaries, but GitHub deletes these after some time, and the workflows of the replacement keep none.
If binaries are offered, a workflow builds them for a version tag with the pins of the repository and keeps them as artifacts of its run, and the author checks and publishes them.
It restores no caches, since other workflows can write to these.
A workflow that publishes by itself was rejected, because it needs write access, with which a compromised action could replace the binaries of earlier releases.

The tag has to agree with the version in the Cabal file.
This doesn’t identify the source, because many commits share a version, so each artifact is named after its commit, which the author compares with the tag.

Since the executable is linked dynamically, a binary only runs on systems that have its libraries, such as a recent enough glibc.
Binaries are offered for Linux only, because macOS blocks a downloaded one that isn’t notarized, which needs an Apple developer account.

## Risks / Trade-offs

- [Documentation promises a static binary that the build does not produce] → List the actual dynamic libraries and CA-certificate requirements from the shipped executable.
- [Proxy access logs record bearer URLs] → Apply the application's redaction contract to the documented proxy configuration and check the logs.
- [Legacy systemd hardening may not suit the replacement] → Test each setting against the replacement before adopting it.
- [Restoring a backup restores revoked authority] → The restore guidance states it, following `add-offline-maintenance`.
- [A rehearsal expands into production changes] → A tightly specified authorized rehearsal may use `/goal`, but cannot silently expand into external production changes.

## Open Questions

- Which reverse proxy the documentation covers, and the bound for graceful shutdown.
- Which platforms CI can affordably prove.
