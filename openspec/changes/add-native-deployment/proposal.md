# Proposal

## Why

Eselsohr 2 runs on NixOS and in a container since `add-nix-flake`, and operators can back up and restore collections since `add-offline-maintenance`.
This change adds what else a server needs every day: a configuration that rejects a misspelled variable, a stop that lets running requests end, a fair order of requests, a reverse proxy that keeps bearers out of its logs, and a way to run without NixOS and containers.
Bearer URLs carry all authority, so TLS, proxy logs, and the access to the listener are part of the security model.
This change covers milestone M11.

## What Changes

- Reject unknown `ESELSOHR_` variables, and document the configuration of the executable and what it needs from the system.
- Let the server listen on a Unix socket, whose access follows the permissions of files, or on a socket that systemd opens, and make a Unix socket the default under systemd.
- Stop within a fixed time after SIGTERM or SIGINT, let requests that end in this time succeed, and cancel the others.
- Tell the operator if the collections directory is gone, or if no title can be fetched because the public origin doesn’t resolve.
- Limit the number of connections, and let the requests to one collection take turns.
- Configure nginx or Caddy through an option of the NixOS module, so that an operator only sets the domain, and document both for other servers: with TLS, without bearers in the logs, and without compressed pages.
- Add a hardened service file, a socket file, and a timer for the daily backup for other Linux servers with systemd, and let the NixOS module take its restrictions from the first one.
- Add a workflow that builds and tests a binary for a version tag, which the author publishes as a GitHub release.
- Document updates, and rehearse the installation, an update, and a restore with the documented commands.

## Capabilities

### New Capabilities

- `deployment`: how the server stops and shares its capacity, the reverse proxy, the service file and the binaries, and what the documentation tells operators about runtime requirements and updates.

### Modified Capabilities

- `runtime-configuration`: unknown `ESELSOHR_` variables fail, the validation receives only variables with this prefix, and the listener can be a Unix socket or one that systemd opens.
- `application-store`: a missing collections directory is a storage fault instead of a denial, and the bindings of a server share the order of its operations.

## Non-goals

- The NixOS module and the container image themselves, their restrictions, and collections, backups, and restores on them, which `add-nix-flake` and `add-offline-maintenance` cover.
- Packages of distributions, binaries for other systems than x86-64 Linux, and services for other init systems.
- Tags and releases, which only the author creates.
- TLS in the application, Kubernetes, and several servers for one data directory.
- Metrics, a request log, and an address for health checks.
- Changes to the author’s servers.

## Dependencies and approval gates

The socket, the shutdown, and the reverse proxy change what the NixOS module and the image promise, so their tasks also correct the capability `nix-packaging`, which `add-nix-flake` hasn’t archived yet.
The update and the exit review also depend on the last commands of `add-offline-maintenance`, because they rehearse what operators do.
The other slices can be built while the other changes are in progress.

No decision is open.
No registry offers the image, so a server without Nix gets it as an archive.

## Impact

- `Eselsohr.Config`, `Eselsohr.Web.Server`, the runtime of the Store, and the executable.
- `nix/module.nix`, `nix/image.nix`, and their tests.
- Files for systemd and the reverse proxies in `v2/contrib/`, which `cut-over-to-root-package` moves to `contrib/`, and a workflow for the binaries.
- The README, whose section about deployment still describes the legacy package first until `cut-over-to-root-package`.
