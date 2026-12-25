# Tasks

One pull request each.
1.1 comes first; 1.2, 2.1, 3.1, and 3.2 are independent of each other afterward.
Only one pull request at a time may change the pins, since each change also writes `nix/hackage.nix` again.

## 1. Package

- [x] 1.1 Build Eselsohr with a new flake.
  - Goal: `nix run` and `nix build` use the same dependencies as Cabal; everything else builds on this package.
  - Scope: `flake.nix` with the package, the checks, and the formatter for three platforms; the package set, the generated expressions, and their check in `nix/`; `scripts/update-nix.sh`, which writes these expressions; the removal of `default.nix`, `shell.nix`, `bin/`, and what refers to them in `.vscode/`, `scripts/check.sh`, and the specs; the paths of the flake in `rewrite.yml`, so that a later change of them doesn’t start the legacy build; the section about Nix in the README, which no longer names `nix develop`; when an agent runs the script and updates `flake.lock` in `AGENTS.md`.
  - Non-goals: the workflow, the shell, the module, a binary cache.
  - Dependencies: none.
  - Completion checks: `nix flake check` on x86-64 Linux; the packages for the other platforms evaluate there without a build; the check fails for a changed version, a changed flag, an unknown setting, another index state, a dependency without a pin, and a changed manifest, each tried by hand; no dependency has a patch, a jailbreak, or a source outside of Hackage; `scripts/check.sh`.
  - Security constraints: every download has a checksum in the repository.
  - Verified on x86-64 Linux: `nix flake check` passed, with the three suites in the sandbox of Nix.
    The packages for ARM Linux and macOS evaluate without a build.
    The check named the cause for a changed version, also of a package that comes with GHC, a changed or missing flag, a missing pin, a pin without an expression, another index state in one of the files, an unknown setting or a second local package in `cabal-v2.project`, a changed manifest, and a new dependency without a pin.
    Apart from GHC and what comes with it, Eselsohr is built from exactly the pinned packages, whose sources come from Hackage without a patch or jailbreak; only `hsc2hs` is the one of GHC.
- [x] 1.2 Run this build in a workflow.
  - Goal: someone notices when the flake and the rest of the repository no longer fit together, without a slower `gate`.
  - Scope: `nix.yml` on three platforms with a pinned installer and a cache of the dependencies; the versions and checksums of the installer in `scripts/versions.env`; its result in `scripts/pull-request.sh list`; failed runs and the wait in a pull request in `AGENTS.md`.
  - Non-goals: a binary cache for users, Nix in `gate`.
  - Dependencies: 1.1.
  - Completion checks: the first run on ARM Linux and macOS passes, which nobody has built before; two runs, of which the second builds no dependency, with their durations here and in the open decision `nix-gate`; a pull request that changes only Haskell code doesn’t start it.
  - Security constraints: read-only permissions, no secret, and signatures still required for everything from the public cache of NixOS.
  - Verified: the workflow passed on all three platforms, on macOS only after two corrections of 1.1, a regular expression and a reference to GHC in the executable.
    Without a cache, it took 6 minutes on x86-64 Linux, 5 on ARM Linux, and 12 on macOS; with one, 2, 1.5, and 4, without building a dependency.
    `scripts/pull-request.sh` tells a missing, running, failed, and successful run apart, tried with finished pull requests and earlier runs.
  - Unverified: a start by the schedule, and that a pull request with only Haskell code doesn’t start it, which the next one shows.

## 2. Development shell

- [ ] 2.1 Add the development shell.
  - Goal: a contributor with Nix needs neither GHCup nor `cabal update`, and Cabal builds no dependency, since Nix has built them once.
  - Scope: the shell in `flake.nix` with the tools of `scripts/versions.env`; a check that their versions agree with this file where they influence the result of `scripts/check.sh`; the README.
  - Non-goals: direnv, editor settings, and the tools for screenshots.
  - Dependencies: 1.1, and a nixpkgs with the final GHC 9.12.5; until then, the freeze file rejects its compiler.
  - Settle first: OpenSpec and Cabal, whose versions in nixpkgs differ from `scripts/versions.env`; Fourmolu 0.20.1.0 has an attribute of its own there.
  - Completion checks: `scripts/check.sh quality` and `build`, and HLS, in `nix develop --ignore-environment` with an empty Cabal directory on x86-64 Linux, where Cabal builds only `eselsohr-v2`; the shell for the other platforms at least in the workflow.

## 3. NixOS module and container image

- [x] 3.1 Add the NixOS module and its test.
  - Goal: a server gets Eselsohr with an import and two options.
  - Scope: `nixosModules.default` with the options of `design.md`, the service and its restrictions, the user, and the command `eselsohr-create-collection`; a NixOS test as a check of the flake on x86-64 Linux; access to the virtualization of the runner in `nix.yml`; an example in the README.
  - Non-goals: a reverse proxy, backups, several instances, and a bound for the shutdown, which `add-native-deployment` settles.
  - Dependencies: 1.1, and 1.2 for the test in CI.
  - Completion checks: the test covers every scenario of the two requirements for NixOS and adds an article through HTTP; its duration in the workflow; `systemd-analyze security` as part of the review.
  - Security constraints: the owner URL reaches neither the journal, the arguments of a process, nor the Nix store; the listener stays on loopback unless the operator changes it.
  - Execution: a second reviewer tries to read or change the collections as another user, and to find the owner URL.
  - Verified on x86-64 Linux: the test takes about half a minute on the runner of GitHub, and eight minutes without KVM.
    A program with the user and restrictions of the service, and of the command, found nothing outside of the data directory that it could write to, except for the files of its own process in `/proc`, which the test leaves out.
    `systemd-analyze security --offline=true` rates the exposure of the service with 1.3 of 10, mostly because it uses the network.
- [x] 3.2 Build a container image from the package.
  - Goal: a Linux server without NixOS runs the same package, without a Dockerfile that installs its own toolchain.
  - Scope: the package `image` for both Linux platforms; `nix/test-image.sh`, which runs it with Docker, also in `nix.yml`; the commands in the README; the open decision `image-registry`; the removal of the container from `add-native-deployment`; the certificates in the task of `add-restricted-metadata-fetch` that enables fetching.
  - Non-goals: a registry, Compose or Kubernetes, an image for macOS, and the removal of the legacy `Dockerfile`.
  - Dependencies: 1.1, and 1.2 for the test on ARM.
  - Completion checks: the test covers every scenario of the two requirements for the image and adds an article through HTTP; the commands of the README with Docker, and by hand with Podman; the size of the image.
  - Security constraints: the owner URL reaches no log; the documented command publishes the port on the loopback address only, and other containers can’t read the requests; no file of the image is writable or gives privileges.
  - Execution: a second reviewer tries to write outside of the volume, and to find the owner URL in what Docker stores.
  - Verified: the test takes less than ten seconds on both Linux runners and in a cloud session.
    It failed for an image without a stop signal, with a writable directory, without `collections`, with a loopback listener, with root as its user, and with the shell of busybox.
    The image has 82 MB, and its archive 28 MB.
    In the default network of Docker, another container could read a request through forged ARP replies; with the documented network, it could neither do this nor reach the port.
    With Podman, the same image started, created a collection, stopped at once, and kept the owner URL out of its log.
  - Unverified: that no core dump of a container is stored; only the limit of the process was checked.

## 4. Review

- [ ] 4.1 Import the flake into a temporary NixOS configuration, build it with and without `follows`, compare the result with the spec, then sync the specs, archive the change, and update the status in `AGENTS.md`.
