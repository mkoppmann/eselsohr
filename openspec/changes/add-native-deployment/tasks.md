# Tasks

One pull request each.
1.1 comes first.
1.2, 2.1, and 3.1 follow in this order, because all of them change how the server starts.
2.2, 2.3, and 3.2 don’t depend on them, slice 4 needs the socket of 1.3, and slices 5 and 6 come last.
A reviewer with a fresh context looks at each pull request; “Execution” names what a second one tries.

## 1. Configuration contract

- [x] 1.1 Reject unknown variables, and document the configuration.
  - Goal: a misspelled variable is noticed at the start, and the README describes how to run the executable without NixOS and without a container.
  - Scope: the executable passes the variables that start with `ESELSOHR_` to `loadConfig`, which fails for one it doesn’t know before it looks for missing or malformed ones; the message with its name and the existing names; a section of the README with the variables, their defaults, the directories, the libraries, and references to the certificates and connections that fetching needs.
  - Non-goals: a configuration file, new variables, a unit for systemd, and the legacy section of the README, which `cut-over-to-root-package` removes.
  - Likely files: `v2/web/Eselsohr/Config.hs`, `v2/app/Main.hs`, `v2/test-web/ConfigTests.hs`, `v2/test-web/ExecutableTests.hs`, `README.md`.
  - Dependencies: none.
  - Completion checks: `scripts/check.sh` with a test that the server and every command name a misspelled variable and change nothing; the variables and defaults of the README compared with the code; the documented commands run by hand from an empty directory; `ldd` of the executable against the list; `nix flake check` and `nix/test-image.sh`, since the module and the image set variables.
  - Security constraints: no message contains a value, and the configuration never sees the other variables.
  - Execution: no second reviewer.
  - Verified on x86-64 Linux by `scripts/check.sh`, the workflow `nix`, and the commands of the README.
- [ ] 1.2 Listen on a Unix socket.
  - Goal: the permissions of files decide which local users can reach the server.
  - Scope: an absolute path in `ESELSOHR_LISTEN` with its checks; the socket with mode 0660, the replacement of an abandoned one, and the refusal of one in use or of another file; the message about the listener; the variable in the README.
  - Non-goals: the module and the container, sockets that systemd passes on, abstract sockets, and another default.
  - Likely files: `v2/web/Eselsohr/Config.hs`, `v2/web/Eselsohr/Web/Server.hs`, a module for the socket if it needs one, `v2/eselsohr-v2.cabal` for `network`, `v2/.hlint.yaml`, `v2/test-web/`.
  - Dependencies: 1.1.
  - Completion checks: `scripts/check.sh` with tests for each scenario of the spec apart from another user, and for a socket whose queue is full; the run on macOS.
  - Security constraints: nobody can connect before the socket has its mode, and only a refused connection lets the server remove a socket.
  - Execution: a second reviewer tries to connect as another user, to take the place of the server, and to make it remove another file.
- [ ] 1.3 Offer the socket on NixOS and in the container.
  - Goal: an operator gets the socket with one option, or with one more directory for the container.
  - Scope: the option `listen` of the NixOS module with a path in `/run/eselsohr`, which systemd creates for the service only, and the address family; the container with a mounted directory in the README; the requirement “NixOS module” of `nix-packaging`, which allows no second writable directory so far.
  - Non-goals: another path on NixOS, and a reverse proxy.
  - Likely files: `nix/module.nix`, `nix/test-module.nix`, `nix/test-image.sh`, `README.md`, the spec of `nix-packaging`.
  - Dependencies: 1.2.
  - Completion checks: `nix flake check` with a test in which a member of the group reaches the server but can’t read the data directory, another user doesn’t reach it, the socket still answers after each command of the module, and the probe finds no other writable place; `nix/test-image.sh` with a mounted directory.
  - Security constraints: without a path, the module allows neither the additional address family nor the directory.
  - Execution: a second reviewer looks for what else the service can reach through the address family.

## 2. Operation

- [ ] 2.1 Stop gracefully.
  - Goal: a restart, an update, and `docker stop` neither cut off a request that would have ended nor leave a transaction open.
  - Scope: handlers for SIGTERM and SIGINT in the executable, which start the shutdown of Warp; the time limit, the cancellation of what is left, and the wait until it has ended; the status 0; the requirement “Container image” of `nix-packaging`, by which the container ends at once, and the shorter time limits of its test.
  - Non-goals: a restart without a pause, a second signal, the signals of the other commands, and another stop signal of the image.
  - Likely files: `v2/app/Main.hs`, `v2/web/Eselsohr/Web/Server.hs`, `v2/test-web/ExecutableTests.hs`, `nix/test-image.sh`, `nix/test-module.nix`.
  - Dependencies: 1.2, which changes how the server opens its listener.
  - Completion checks: `scripts/check.sh` with tests of the executable for each scenario of the spec; an addition whose collection another process blocks at the moment of the signal; the status of the stopped container and service, also with SIGTERM; the run on macOS.
  - Security constraints: the lock of the collections directory is held until the process has ended, and no message contains a path.
  - Execution: a second reviewer stops the server at many random moments during writes and compares the collections with the responses.
- [ ] 2.2 Report a missing collections directory.
  - Goal: the operator learns from the log that the collections are gone.
  - Scope: the comparison of the open lock file with the one at its path after the file of a collection is missing, and the fault that follows.
  - Non-goals: opening the new directory, a check in intervals, and an address for health checks.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Lock.hs`, `v2/persistence/Eselsohr/Store/SQLite/Open.hs`, `v2/runtime/`, `v2/app/Main.hs`, the tests of these parts.
  - Dependencies: none.
  - Completion checks: `scripts/check.sh` with tests that remove and replace the directory while the server runs, and that a missing collection in an unchanged directory still gives the response of an invalid link.
  - Security constraints: the response is the same for each identifier, and no message contains a bearer.
  - Execution: no second reviewer.
- [ ] 2.3 Report an origin that doesn’t resolve.
  - Goal: the operator learns from the log why articles get no titles.
  - Scope: the result with which the network handler tells this failure from others, and the message at its first occurrence.
  - Non-goals: a check at the start, and messages about other failed fetches.
  - Likely files: `v2/fetch/`, `v2/app/Main.hs`, `v2/test-fetch/`, `nix/test-fetch.nix`.
  - Dependencies: none.
  - Completion checks: `scripts/check.sh` and `nix build .#checks.x86_64-linux.fetch` with several additions and one message.
  - Security constraints: the message contains nothing from a request, and the holder learns nothing new.
  - Execution: no second reviewer.

## 3. Capacity

- [ ] 3.1 Limit the connections.
  - Goal: the server handles a fixed number of connections at once, and further ones wait.
  - Scope: the wait for a free place before Warp accepts a connection, which a shutdown ends; the time after which an idle connection ends; `LimitNOFILE` of the module, if the limit makes it unnecessary.
  - Non-goals: a limit for each client, which the proxy has.
  - Likely files: `v2/web/Eselsohr/Web/Server.hs`, `v2/test-web/ServerTests.hs`, `nix/module.nix`.
  - Dependencies: 2.1.
  - Settle first: the number, from the descriptors and the memory that a request needs, including a fetch and the files of a collection.
  - Completion checks: `scripts/check.sh` with a test that opens more connections than allowed, gets an answer once others end, and finds no operator message; the same by hand with a limit of 1,024 descriptors, also while titles are fetched; a shutdown while all places are taken.
  - Security constraints: every connection gives its place back, also after an exception.
  - Execution: a second reviewer measures how long a page takes with many idle and slow connections.
- [ ] 3.2 Let the requests to one collection take turns.
  - Goal: how long a request waits doesn’t depend on how many another link of the same collection sends.
  - Scope: an order for the operations of each collection in the runtime of the Store, created by the executable; the places of each presented bearer; the busy response when none becomes free in time; the removal of an order that nobody uses anymore.
  - Non-goals: an order across processes, parallel reads, priorities, and a variable.
  - Likely files: `v2/runtime/Eselsohr/Store/Runtime.hs`, `v2/runtime/Eselsohr/Store/Runtime/Host.hs`, a new module for the order, `v2/test-sqlite/RuntimeTests.hs`, `v2/app/Main.hs`.
  - Dependencies: none; its new module changes the manifest.
  - Settle first: the places of a bearer and the longest wait, by measuring full collections with many parallel requests before and after the change, also with bearers that aren’t accepted.
  - Completion checks: `scripts/check.sh` with tests of the order without a clock, of a cancelled request that waits or runs, of an exception inside of an operation, and of two collections; the measurements in the description of the pull request.
  - Security constraints: a place is given back in every case; the places of a bearer are counted before its secret is checked, so an unknown one must not take those of another; the response to an unknown bearer reveals nothing new.
  - Execution: a second reviewer checks that a revocation succeeds beside many requests of other links.

## 4. Reverse proxy

- [ ] 4.1 Document nginx on NixOS, and test it.
  - Goal: an operator can copy options that keep bearers private.
  - Scope: the options of NixOS for nginx in the README with HTTPS, HSTS, the socket of 1.3, uncompressed pages, logs without paths and queries, and limits for each client; a test in virtual machines that takes them from the README.
  - Non-goals: options for nginx in the module, how to get a certificate, and a firewall.
  - Likely files: `README.md`, `nix/test-module.nix` or a test of its own.
  - Dependencies: 1.3.
  - Settle first: the limits, which a holder with a full collection and a browser that opens several pages at once must not reach, and how they count the addresses of an IPv6 network.
  - Completion checks: `nix flake check` with a test for each scenario of the spec about the proxy, which looks for the bearer in all logs of the machine, also while the server is stopped or too slow and after a rejected request.
  - Security constraints: the limits apply to forms as well as to pages, and Eselsohr still trusts no header with the address of a client.
  - Execution: a second reviewer looks for requests that reach a log, such as malformed, oversized, and cut off ones.
- [ ] 4.2 Document the proxy in front of a container.
  - Goal: an operator without NixOS gets the same behavior.
  - Scope: the configuration of 4.1 as a file for nginx; the list of what any other proxy has to do; the removal of the shorter lists from the README.
  - Non-goals: a proxy in a container, and a tested configuration for a second one.
  - Likely files: `README.md`, `nix/test-image.sh` if a test stays small.
  - Dependencies: 4.1.
  - Completion checks: the file with a container by hand, with the same requests as in 4.1 and the logs afterward.
  - Security constraints: the same as in 4.1.
  - Execution: no second reviewer if the file only differs from 4.1 in its paths.

## 5. Updates

- [ ] 5.1 Document updates, and rehearse all procedures.
  - Goal: an operator can update without losing data, and every documented command is known to work.
  - Scope: a section of the README about updates of the module and of the container, with the backup before them and the way back; a rehearsal of installation, update, and restore on NixOS and with the container.
  - Non-goals: automatic updates, a migration, and the author’s servers.
  - Likely files: `README.md`, `nix/test-module.nix`, `nix/test-image.sh`.
  - Dependencies: all tasks before it, and `add-offline-maintenance`.
  - Completion checks: the commands of the README, run in this order on a virtual machine with NixOS and with Docker, from an earlier commit with the same format of collections to the current one, and back; requests during the update; the results here.
  - Security constraints: the way back restores no revoked link without a warning in the guide.
  - Execution: a second reviewer follows the README with slips, such as a step that is left out, repeated, or interrupted.

## 6. Exit review

- [ ] 6.1 Review the change against its specs: the restart and the shutdown while busy, the logs of the server and the proxy, the configuration of module, image, and executable, and the rehearsal; verified by Build, Test, Quality, HLS, Specs, and Diff checks, by the tests of the flake, and by a list of what nobody has tried on a real server.
