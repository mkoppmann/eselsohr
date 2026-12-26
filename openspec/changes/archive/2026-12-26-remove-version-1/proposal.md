# Proposal

## Why

Eselsohr 2 uses nothing of version 1, which no longer builds with the pinned GHC.
Its workflows still delay every pull request that touches a shared file by half an hour, and its directories `app/`, `src/`, and `test/` occupy the paths to which [cut-over-to-root-package](../2026-12-26-cut-over-to-root-package/proposal.md) moves Eselsohr 2.

## What Changes

- **BREAKING**: remove version 1 with its workflows, its container image, and its service files. Its collections and links don’t have to keep working.
- Say in the README that its link to version 1 shows the code base before LLMs touched it.
- Let `gate` require the same jobs for every pull request.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `development-workflow`: one Cabal package, a `gate` without legacy jobs, no scan of the legacy image, and a link to version 1.

## Non-goals

- Changes of Eselsohr 2, its name, or its paths.
- A successor of the script for FreeBSD, which nobody could test.

## Dependencies and approval gates

It depends on no other change.
Whether something replaces the scan of the image is the open decision [image-scan](../../../decisions/image-scan.md).

## Impact

- `app/`, `src/`, `static/`, `test/`, `contrib/`, `eselsohr.cabal`, `cabal.project`, `Setup.hs`, `CHANGELOG.md`, `Dockerfile`, and `.dockerignore`.
- The workflows `ci.yml` and `code-scanning.yml`, and the jobs of `rewrite.yml` that call them.
- `hie.yaml`, `AGENTS.md`, `openspec/config.yaml`, the README, and the links of archived changes to files of version 1.
