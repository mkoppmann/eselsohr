# Tasks

One pull request each, in this order.

## 1. Removal

- [x] 1.1 Remove the workflows of version 1.
  - Goal: no pull request builds version 1 or its image anymore.
  - Scope: `ci.yml`, `code-scanning.yml`, and the jobs `changes`, `legacy`, and `image` of `rewrite.yml`; the exceptions for whitespace in `scripts/check.sh`, with a correction of `scorecards.yml`; the sentences about the legacy build in `AGENTS.md`; the links to both workflows in `openspec/`.
  - Checks: `gate` fails in a draft for a failed and a skipped job, and its script also for a cancelled one; no job of a pull request may write.
  - Review: it relies on `image-scan`, so it gets the label `review-first`.
- [x] 1.2 Remove the code of version 1.
  - Goal: the repository contains only Eselsohr 2.
  - Scope: the other files listed in the [proposal](proposal.md#impact); the statements about the legacy package in `AGENTS.md`, `openspec/config.yaml`, and comments; the sentence of the README that links to version 1, which should name the reason for the link; the links to removed files in `openspec/`.
  - Checks: `scripts/check.sh`, `nix flake check --no-build`, a search for `legacy`, `eselsohr-exe`, and `Lib.`, and every relative link.

## 2. Exit review

- [ ] 2.1 Compare the repository with the specs, archive the change, and check every relative link, also those of `image-scan`.
