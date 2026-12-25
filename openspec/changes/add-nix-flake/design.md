# Design

## Context

The flake of the legacy package had outputs for x86-64 Linux and Intel Macs, an implicit nixpkgs input from 2024, global `allowBroken`, a project without version bounds, and an override of base32 that disables its tests and its broken mark.
`default.nix` and `shell.nix` only translated it for Nix without flakes.

A prototype on x86-64 Linux with nixos-unstable of 2026-12-16 answered the main questions:

- 75 packages of the freeze file don’t come with GHC. In nixpkgs, 12 of them have another version, among them Warp, `network`, and a Bluefin that is too old for Eselsohr, and some others carry patches or ignore their version bounds.
- Its GHC 9.12.5 is still a release candidate, with which nixpkgs builds all of its Haskell programs. The libraries that come with it have the pinned versions, except for `ghc-internal` and `ghc-boot-th`, whose versions contain the one of GHC.
- With the pinned versions and flags, Eselsohr builds in the sandbox of Nix, and its three test suites pass.
- On four cores, this takes six minutes if only GHC and the C libraries come from the public cache of NixOS, and one minute if the dependencies are built already. These take 230 MB, without GHC.
- The result needs 77 MB with all of its libraries, and doesn’t refer to GHC.

## Goals / Non-Goals

**Goals:**

- The flake is the shortest way to run, develop, and deploy Eselsohr for someone who has Nix.
- It ships the Haskell packages that the tests and the advisory check cover, apart from GHC.
- `gate` doesn’t become slower, and a contributor without Nix can change everything except the dependencies.

**Non-Goals:**

- An abstraction over nixpkgs, such as haskell.nix, flake-parts, or flake-utils.

## Decisions

### Dependencies from Hackage, as pinned

`cabal-v2.project.freeze` stays the only place that decides about versions and flags.
From nixpkgs, the flake takes GHC, the packages that come with it, the C libraries, and the tools that build a Haskell package, but no other Haskell package.
Its check compares the versions and flags with the freeze file, so a change of the pins without the Nix files fails instead of shipping a second set of versions.

| Alternative | Why not |
| --- | --- |
| The Haskell packages of nixpkgs, without version bounds | Most of them come from the public cache, but the tests and advisories don’t cover them, and Warp currently has published advisories. |
| The packages of nixpkgs, replaced only where the version or flags differ | It saves no time, because a replaced QuickCheck already changes the build of nearly every other package, and keeps patches of nixpkgs under an unchanged version. |
| haskell.nix | It reads the Cabal project itself, but brings its own infrastructure, a slow evaluation, and a cache that users have to trust. |
| One derivation that runs Cabal with downloaded sources | It compiles faster from nothing, but would be our own build system for Haskell in Nix. |

GHC is the exception, because compiling another one takes longer than everything else together.
The advisory check therefore doesn’t cover the GHC of the flake.
As long as this is a release candidate, the test suites are the evidence that it works for Eselsohr.

### Generated expressions in the repository

cabal2nix writes the expression of Eselsohr to `nix/eselsohr-v2.nix`, and those of the dependencies with their checksums to `nix/hackage.nix`.
A script updates both within seconds after a change of the manifest, the pins, or GHC.
A check fails if they don’t fit the manifest, the versions, the flags, or the index state; it doesn’t notice other edits by hand, because it would need the package index for that.
It asks cabal2nix for x86-64 Linux on every platform, since the result depends on it.

nixpkgs could also generate them while it evaluates the flake, without any files in the repository.
But then nobody could evaluate the configuration of a Linux server on a Mac without a Linux builder, and every evaluation would build first.

Someone who changes a dependency without having Nix leaves the Nix workflow red, and another person or an agent runs the script.
The cloud sessions of the agents contain Nix already.

### nixpkgs from its channel

The input is the archive of `nixos-unstable` from `channels.nixos.org`, and `flake.lock` pins a numbered release of it.
It has the same content as the branch on GitHub, but the cloud sessions can reach it.
An importing flake can replace it through `follows`, which changes GHC and the C libraries to versions that nobody tested with Eselsohr.

`flake.lock` is updated in the health pass between two milestones, and earlier if someone learns of an advisory for GHC or a C library, since no check looks for these.

### A workflow beside `gate`

`nix.yml` builds the checks of the flake on all three platforms every night, after a push to `rewrite` that changes their inputs, and for a pull request that does so.
The code that fetches titles is one of these inputs, because only a test in virtual machines runs it with a real network.
`scripts/pull-request.sh merge` waits for it in such a pull request, but `gate` doesn’t.
A change of the code alone rarely breaks only Nix, because both builds have the same versions, and the next nightly run finds the rest.
Whether `gate` should wait is the open decision [nix-gate](../../decisions/nix-gate.md).

The dependencies are kept in the cache of GitHub Actions under a key of the platform, `flake.lock`, and the files in `nix/` that describe them.
It contains only what the public cache of NixOS lacks, which leaves the download of GHC and the build of Eselsohr itself for a run without changed inputs.
Nix comes from the installer of the NixOS project, with its version and checksums in `scripts/versions.env`, since an action would be one more dependency.

### Development shell

The shell contains GHC with all pinned dependencies, Cabal, HLS, Fourmolu, HLint, and what `scripts/check.sh` needs besides them.
In the prototype, Cabal uses the libraries of the shell and only builds Eselsohr, so the commands in `AGENTS.md` stay the same.

This needs the final GHC 9.12.5 in nixpkgs.
The freeze file names the version of `ghc-internal`, which differs in the release candidate, so Cabal rejects this compiler; the prototype left out these two pins.
A second project file without pins would get around it for a few weeks and stay forever, so the shell waits instead.

### NixOS module

`services.eselsohr` has the options `enable` and `package`, and `publicOrigin`, `listen`, and `collectionQuota` for the environment variables of the application.
The module passes on the origin and the listener as they are, so that only the application decides what is valid.
The data directory is always `/var/lib/eselsohr`, which systemd creates with access for the service user only.
The service itself creates the `collections` directory in it, because systemd acts as root and shouldn’t handle a path that a compromised service can replace.
Two instances on one server, or another directory, are left to whoever needs them.

Creating a collection needs the user, the directories, and the origin of the service, so the module installs the command `eselsohr-create-collection`, which root runs.
It starts the executable as a transient unit with the settings of the service, which also creates the directories if the service has never run.
The output of this unit goes to the terminal and not to the journal, because it contains the owner bearer.

The module opens no port in the firewall and configures no reverse proxy, because this depends on the server.
What the proxy has to do is part of `add-native-deployment`.

The service starts from the restrictions of the [legacy unit](../../../contrib/systemd/eselsohr.service).
Its user is fixed, because the data of a dynamic one would be in `/var/lib/private`, where a backup of `/var/lib/eselsohr` only finds a symbolic link.
It can’t reach `/tmp` instead of having a private one, which would be a second place to write to; SQLite keeps its temporary data in memory.
It also can’t reach the directories that `ProtectSystem=strict` leaves partly writable, such as `/dev/shm`, nor use io_uring, which would open the sockets of other services despite `RestrictAddressFamilies`.
Core dumps are off, because they would contain bearers.
The limit of open files is higher than usual, since each connection needs a descriptor.
`add-native-deployment` can take these settings over for a plain unit.

A test runs the module in a virtual machine.
To check the restrictions, it replaces Eselsohr by a program that lists every place it may write to, once as the service and once through the command.
It only runs on x86-64 Linux, since the ARM runners of GitHub offer no virtualization.

### Container image

The image is for Linux servers without NixOS.
It contains the package and what it refers to, without a base image, whose updates we would have to follow.
More than a quarter of its size are libraries that the GHC of nixpkgs links for stack traces, among them curl, and only another GHC would get rid of them.

The image has no shell that could prepare its start, but contains the data directory with `collections` in it, which Docker copies into a new volume together with their owner.
If the operator mounts a directory of the host instead, it needs the same content, with the user 65532 as its owner and without access for others.

`nix build` writes an archive for `docker load`.
nixpkgs also offers a script that streams the image without storing it, but this script never ends if `docker load` fails, for example because the user may not talk to Docker.

The image sets two variables: the data directory, and a listener on all addresses, because nobody outside of a container can reach its loopback address.
The documented command publishes the port on the loopback address of the host instead, since Docker opens a port without an address to the network, past the rules of a firewall such as ufw.
The container also gets a Docker network of its own.
In the default network, every other container could send requests to Eselsohr, and one with a root user could redirect the traffic of the reverse proxy to itself, including the paths with bearers.

The public origin has no default, because a wrong one would only be noticed in the first link.

Collections are created with `docker exec`, which uses the settings and the volume of the running container.
A second container for this command would write the owner URL to its log, and with some log drivers from there to the journal.

Linux doesn’t deliver SIGTERM to the first process of a container unless this process handles it, and the runtime of GHC only handles SIGINT.
The image therefore names SIGINT as its stop signal; otherwise, Docker would wait ten seconds and then kill Eselsohr.
The container then ends with the status 255, as if it had failed, until `add-native-deployment` adds a graceful shutdown.

The user of the image can only write to its volume, to the shared memory and message queues of the container, and to the files of its own process in `/proc`, also without `--read-only`.
Restrictions that only the command can set are part of the documentation: a read-only root file system, in case an image contains a writable file by mistake, and a limit of zero for core dumps, which would contain bearers.
The kernel leaves this limit to the program that collects the dumps, if there is one; systemd-coredump respects it, as the test of the NixOS module shows.
Dropping capabilities would change nothing, because the user has none and the image contains no program that could give it one.

The image is tested by a script with Docker instead of a virtual machine, because this takes seconds, also without KVM, and works on the ARM runners too.
It isn’t published; see the open decision [image-registry](../../decisions/image-registry.md).

## Risks / Trade-offs

- [Users of the flake compile the dependencies themselves, for six minutes after each update] → Accepted for now; see the open decision [nix-cache](../../decisions/nix-cache.md).
- [A failure that only Nix shows reaches `rewrite` and stays until the next night] → `scripts/pull-request.sh list` shows failed nightly runs, and repairing them comes before other tasks.
- [The generated files add work to each change of the pins] → One script writes them, and the check names what is missing.
- [A setting in `cabal-v2.project` that isn’t a flag, such as an option for the C compiler, doesn’t reach Nix] → The check fails for a setting it doesn’t know.
- [The image keeps its C libraries until someone builds and loads it again] → The README says so; without a registry, no tool can do this for the operator.
- [Fetching titles needs the certificates of the trusted authorities, which the image doesn’t contain] → `add-restricted-metadata-fetch` adds them before it enables fetching.
- [Tests with time limits can fail while a busy server builds the package] → An importing flake can turn them off with `haskell.lib.dontCheck`.

## Open Questions

- [nix-gate](../../decisions/nix-gate.md), [nix-cache](../../decisions/nix-cache.md), and [image-registry](../../decisions/image-registry.md).
