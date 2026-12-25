# Proposal

## Why

Eselsohr 2 runs on NixOS and in a container since `add-nix-flake`, and operators can back up and restore collections since `add-offline-maintenance`.
This change adds what else a server needs every day: a configuration that rejects a misspelled variable, a stop that lets running requests end, a fair order of requests, and a documented reverse proxy that keeps bearers out of its logs.
Bearer URLs carry all authority, so TLS, proxy logs, and the access to the listener are part of the security model.
This change covers milestone M11.

## What Changes

- Reject unknown `ESELSOHR_` variables, and document the configuration of the executable and what it needs from the system.
- Let the server listen on a Unix socket, whose access follows the permissions of files.
- Stop within a fixed time after SIGTERM or SIGINT, let requests that end in this time succeed, and cancel the others.
- Tell the operator if the collections directory is gone, or if no title can be fetched because the public origin doesn’t resolve.
- Limit the number of connections, and let the requests to one collection take turns.
- Document a reverse proxy with TLS that logs no bearer, compresses no page, and limits its clients, and test this configuration.
- Document updates, and rehearse the installation, an update, and a restore with the documented commands.

## Capabilities

### New Capabilities

- `deployment`: how the server stops and shares its capacity, and what its documentation tells operators about the reverse proxy, the runtime requirements, and updates.

### Modified Capabilities

- `runtime-configuration`: unknown variables fail, and the listener can be a Unix socket.
- `application-store`: a missing collections directory is a storage fault instead of a denial.
- `module-authority`: the code that validates the configuration receives only the variables of Eselsohr.

## Non-goals

- The NixOS module and the container image themselves, their restrictions, and collections, backups, and restores on them, which `add-nix-flake` and `add-offline-maintenance` cover.
- A systemd unit without NixOS and binaries for download, unless the open decision [other-servers](../../decisions/other-servers.md) asks for them.
- TLS in the application, Kubernetes, and several servers for one data directory.
- Metrics, a request log, and an address for health checks.
- Changes to the author’s servers.

## Dependencies and approval gates

The socket and the shutdown change what the NixOS module and the image promise, so their tasks also correct the capability `nix-packaging`, which `add-nix-flake` hasn’t archived yet.
The update and the exit review also depend on the last commands of `add-offline-maintenance`, because they rehearse what operators do.
The other slices can be built while the other changes are in progress.

Open decisions with assumptions: [other-servers](../../decisions/other-servers.md) and [reverse-proxy](../../decisions/reverse-proxy.md).
How the image reaches a server without Nix is the open decision [image-registry](../../decisions/image-registry.md) of `add-nix-flake`.

## Impact

- `Eselsohr.Config`, `Eselsohr.Web.Server`, the runtime of the Store, and the executable.
- `nix/module.nix`, `nix/image.nix`, and their tests.
- The README, whose section about deployment still describes the legacy package first until `cut-over-to-root-package`.
