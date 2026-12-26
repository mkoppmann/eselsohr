# Tasks

One pull request each, whose checks and reviews follow `AGENTS.md`.
1.2, 1.3, and 5.1 come first, in this order, because the proxies and the binaries need the socket and the service file.
2.1 needs 1.2, 3.1 needs 2.1, 4.1 needs 1.3, 4.2 needs 4.1, 4.3 needs 4.2 and 5.1, and 5.2 needs 5.1.
2.2, 2.3, and 3.2 don’t depend on anything, and slices 6 and 7 come last.
“Review” names what a second reviewer tries.

## 1. Configuration contract

- [x] 1.1 Reject unknown variables, and document the configuration.
- [x] 1.2 Listen on a Unix socket.
  - Goal: the permissions of files decide which local users can reach the server.
  - Scope: an absolute path in `ESELSOHR_LISTEN`, the socket with mode 0660, the replacement of an abandoned one, and the README.
  - Non-goals: the module, the container, and abstract sockets.
  - Checks: tests for each scenario of the spec apart from another user, and for a full queue; macOS.
  - Security: nobody can connect before the socket has its mode, and only a refused connection lets the server remove it.
  - Review: connect as another user, take the server’s place, or make it remove another file.
- [x] 1.3 Use the socket on NixOS and in the container.
  - Goal: on NixOS, the service listens on `/run/eselsohr/socket` by default.
  - Scope: a socket that systemd opens; the container with a mounted directory in the README; the spec `nix-packaging`.
  - Checks: a member of the group reaches the server but not the data directory, another user reaches neither, the socket still answers after each command of the module, and no request starts a stopped service; macOS; `nix/test-image.sh`.
  - Review: whether the service or a member of the group can replace the socket, and which other sockets the service reaches.

## 2. Operation

- [x] 2.1 Stop gracefully.
  - Goal: a restart cuts off no request that would have ended, and leaves no transaction open.
  - Scope: handlers for SIGTERM and SIGINT, the time limits, and the status 0; the spec `nix-packaging`, by which the container ends at once.
  - Checks: tests for each scenario, and for a blocked collection; the status of the service and the container, also with SIGTERM; macOS.
  - Security: the process holds its lock until the end, and no message contains the path of a request.
  - Review: stop it at random moments during writes, and compare the collections with the responses.
- [x] 2.2 Report a missing collections directory.
  - Goal: the operator learns from the log that the collections are gone.
  - Scope: if the file of a collection is missing, compare the open lock file with the one at its path, and report a fault if they differ.
  - Non-goals: opening the new directory, and a check in intervals.
  - Checks: tests that remove and replace the directory while the server runs, and that a missing collection in an unchanged directory still gives the response of an invalid link.
  - Security: the response is the same for each identifier, and no message contains a bearer.
- [x] 2.3 Report an origin that doesn’t resolve.
  - Goal: the operator learns from the log why articles get no titles.
  - Scope: the message at the first failed lookup, also if its fetch has already ended.
  - Non-goals: a check at the start, and messages about other failed fetches.
  - Checks: `nix build .#checks.x86_64-linux.fetch` with several additions and one message.
  - Security: the message contains nothing from a request, and the holder learns nothing new.

## 3. Capacity

- [x] 3.1 Limit the connections.
  - Goal: the server handles a fixed number of connections at once, and further ones wait.
  - Scope: the number, from what a request with a fetch needs; the wait before Warp accepts a connection; the time after which an idle one ends; `LimitNOFILE`, if it becomes unnecessary.
  - Checks: tests with more connections than allowed, and of a shutdown while all places are taken; by hand with 1,024 descriptors while titles are fetched.
  - Security: every connection gives its place back, also after an exception.
  - Review: how long a page takes beside many idle and slow connections.
- [x] 3.2 Let the requests to one collection take turns.
  - Goal: many requests of one link don’t delay those of another one for long.
  - Scope: an order for each collection, which disappears once nobody waits; the places of each bearer, counted before its secret is checked; the busy response.
  - Settle first: the places and the longest wait, by measurements.
  - Checks: tests without a clock, of a cancelled request, an exception, and two collections.
  - Security: a place is always given back, and an unknown bearer takes none of another one.
  - Review: whether a revocation succeeds beside many requests of other links.

## 4. Reverse proxy

- [x] 4.1 Configure nginx through the NixOS module.
  - Goal: an operator only sets the public origin and `reverseProxy = "nginx"`.
  - Scope: the option, with everything that `design.md` lists for a proxy; the README, and the spec `nix-packaging`, which rules out a proxy.
  - Settle first: limits that a browser with several full pages doesn’t reach, and how they count IPv6 addresses.
  - Checks: the scenarios of the spec in virtual machines, with a second website, gzip, and Brotli.
  - Review: requests that reach a log, such as malformed, oversized, redirected, cut off, and rejected ones, also while the server is stopped or slow.
- [x] 4.2 Configure Caddy through the NixOS module.
  - Goal: `reverseProxy = "caddy"` gives the same as 4.1 without limits for clients, and Caddy gets the certificate.
  - Scope: the second value of the option, the test of 4.1 for both, and the documentation, which recommends nginx if strangers can reach the server.
  - Non-goals: a Caddy with plugins.
  - Checks: the same as in 4.1, also with the level INFO; the general log keeps its level for other websites; a form that arrives slowly takes no connection to Eselsohr.
  - Review: the same as in 4.1.
- [x] 4.3 Document both proxies for other servers.
  - Goal: an operator without NixOS gets the same behavior.
  - Scope: a file for nginx and one for Caddy in `v2/contrib/`, for the service and for the container; the documentation with links to them and the list of what any other proxy has to do.
  - Non-goals: how to get a certificate for nginx, and a proxy in a container.
  - Checks: a test of both files in virtual machines, with the scenarios of 4.1 and 4.2.

## 5. Servers without NixOS and containers

- [x] 5.1 Add a service file for systemd.
  - Goal: other Linux servers run an executable with the restrictions of the NixOS module.
  - Scope: `eselsohr.service`, from which the module takes its restrictions, `eselsohr.socket`, and a timer for the daily backup in `v2/contrib/systemd/`; the README; the paths of the workflow `nix`.
  - Non-goals: other init systems, and a package.
  - Checks: `nix flake check`; `scripts/test-systemd.sh`, which installs the files as the README does, on Ubuntu 24.04, also in the workflow.
  - Security: every setting that the module had before is still in effect.
- [x] 5.2 Build a binary for a version tag.
  - Goal: a tag of the author leads to a tested draft of a release.
  - Scope: a workflow that compares the tag with the version, runs the binary with the files for systemd, and attaches all of them to a draft; the installation from a release in the README.
  - Non-goals: publishing, and tags by agents.
  - Checks: the workflow without a tag, which creates no draft; the job for the draft stays untested until the first tag.
  - Security: only this job may write, it runs no code of the project, and every action is pinned.

## 6. Updates

- [x] 6.1 Document updates, and rehearse all procedures.
  - Goal: an update loses no data, and every documented command works.
  - Scope: updates of the module, the container, and the binary in `v2/OPERATING.md`, with a backup first and the way back; a rehearsal.
  - Non-goals: automatic updates.
  - Dependencies: all tasks before it, and `add-offline-maintenance`.
  - Checks: the commands of the README and `v2/OPERATING.md`, from an earlier commit with the same format of collections to the current one and back, with requests meanwhile.
  - Security: the way back warns that revoked links work again.
  - Review: follow both with slips, such as a repeated or missing step.

## 7. Exit review

- [x] 7.1 Review the change against its specs: the shutdown while busy, the logs of the server and both proxies, the configuration of module, image, service file, and executable, and the rehearsal; list what nobody has tried on a real server.
  - Unverified, since everything ran in virtual machines, containers, or CI:
    - months of real use, with phones
    - Let’s Encrypt, replaced by a test authority
    - the draft of a release, and updates of the flake from GitHub
    - NixOS with a boot loader, or on ARM
    - Debian 13, SELinux, or no systemd
    - backups on a network drive
    - another format of collections
