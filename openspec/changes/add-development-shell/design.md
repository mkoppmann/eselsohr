# Design

## Context

The [flake](../../../flake.nix) builds Eselsohr with the versions and flags of the freeze file, but takes GHC from nixpkgs, whose GHC 9.12.5 is still a release candidate.
The freeze file names the version of `ghc-internal`, which differs in this release candidate, so Cabal rejects its compiler.
In a prototype of the shell without the pins of `ghc-internal` and `ghc-boot-th`, Cabal used the libraries of the shell and only built Eselsohr.

## Goals / Non-Goals

**Goals:**

- A contributor with Nix enters one command and can build, test, and check Eselsohr with the commands in [AGENTS.md](../../../AGENTS.md).

**Non-Goals:**

- Another list of tool versions beside `scripts/versions.env`.

## Decisions

### Dependencies built by Nix

The shell contains GHC with all pinned dependencies, Cabal, HLS, Fourmolu, HLint, and what `scripts/check.sh` needs besides them.
A shell with GHC and Cabal alone would be simpler, but Cabal would then build every dependency again.

### Wait for the final GHC

A second project file without the two pins would make the shell possible now, but someone would have to remove it later, and until then, the shell and CI would use different project files.

## Risks / Trade-offs

- [nixpkgs contains other versions of Cabal, OpenSpec, and Markdownlint than `scripts/versions.env`] → The task settles which differences matter.
- [The tools of the shell and of CI drift apart] → A check compares the versions that influence the result of `scripts/check.sh`.
