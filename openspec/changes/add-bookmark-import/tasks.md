# Tasks

One pull request each, in the order of the numbers.

## 1. Import

- [x] 1.1 Read bookmark files.
  - Goal: a pure function turns the bytes of a file into bookmarks with valid values, and tells what it left out.
  - Scope: the counterpart of `renderBookmarkFile` in the domain, and the character references, which it shares with the titles of pages.
  - Checks: a property that reads every export again; tables of odd files, such as missing quotes and end tags, other cases of names, and invalid values; the time for large files without a single valid tag, and for numbers with thousands of digits.
  - Execution: a second reviewer tries to lose a bookmark without a message, and to make the function slow.
- [ ] 1.2 Add the command `import`.
  - Goal: an operator can import a file beside a running server.
  - Scope: the articles with their times, the transaction, the messages, and the documents: a section in `docs/operating.md`, the commands in `docs/architecture.md`, and the input from others in `docs/security-model.md`.
  - Checks: SQLite tests of stored URLs, the last free places, a deleted collection, and failures in the middle and at the end; tests of the executable, with a round trip through `export`, a terminal, and a closed input.
  - Execution: a second reviewer tries to change a stored article, exceed the quota, or store a part.
- [ ] 1.3 Offer the import on NixOS and in the container.
  - Scope: `eselsohr-import`, and both installations in the guide.
  - Checks: the workflow `nix`, in which each of them imports an export, and neither the journal nor the log contains a title.

## 2. Exit

- [ ] 2.1 Try the import with real programs, compare it with the specs, and archive the change.
  - Scope: exports of Firefox, Chromium, and linkding; how long an import of 5,000 articles blocks submissions; the purpose of `collection-maintenance`, which should name the import.
  - Checks: `scripts/check.sh`.
