# Design

## Context

Version 1 needs GHC 9.8, and nothing in `v2/`, `nix/`, or `scripts/` reads its files.
Before 1.1, a job of `rewrite.yml` decided whether a pull request builds it, and `gate` accepted its jobs only if they succeeded or weren’t needed.

## Goals / Non-Goals

**Goals:**

- One application in the repository, and one set of checks for `gate`.

**Non-Goals:**

- Version 1 as reference material in the tree.

## Decisions

### Removal before the move

`v2/app`, `v2/src`, and `v2/test` can only move to the root once the directories of version 1 with the same names are gone.
In the opposite order, or in one step, the diff would show files of Eselsohr 2 as changes of version 1.

### Workflows first

A pull request runs the workflows that it contains.
Once the first one removes the jobs for version 1, no later one builds it, and the deletion of the code can’t turn `gate` red.

### Version 1 at its last commit

The README links to the commit `0ea57063ffea77251e83331b81a1fe87cf4294f0`, the last one before the rewrite began and still the head of `main`.
This commit stays in the history of the default branch, so the link works without `main` and without a tag, which only the author can set.
A tag gives it a readable name later, as [cut-over-to-root-package](../2026-12-26-cut-over-to-root-package/design.md#what-only-the-author-can-do) describes.

Archived designs cite files of version 1 as evidence, so their relative links become links to the same commit, or to a later one that matches the text.
Those to workflows have to change before `rewrite.yml` gets the free name `ci.yml`, because they would then lead to the wrong file.

### No scan of the new image

Trivy and Hadolint read the `Dockerfile` of version 1 and the Debian packages in its image.
The image of the flake has neither.
The nightly comparison with advisories covers its Haskell packages and SQLite, but not the C libraries from nixpkgs, such as glibc, GMP, and zlib.

The advisories of Debian, with which the pinned SQLite is compared, name the versions in which Debian fixed a problem, while nixpkgs often adds a patch or takes another release with the fix.
vulnix, which compares with the NVD, guesses products from the names of packages.
Both would need a review every few weeks, and most matches concern OpenSSL, to which the image refers although Eselsohr never calls it.
The remedy is `nix flake update` in any case, which each health pass runs.

This drops the requirement that a scanner covers whatever gets deployed, so [image-scan](../../../decisions/image-scan.md) asks the author.

## Risks / Trade-offs

- [A mistake in `gate` lets a red pull request pass] → The first task tries `gate` with a failing job.
- [A known defect in a C library of the image stays unnoticed between two health passes] → `nix-packaging` says that no comparison covers these libraries.
- [GitHub may keep open alerts of the removed scanners] → Only the author can see and delete them, on the page for code scanning.
