# Tasks

One pull request for all of them, with at least one commit for each.

## 1. Import and export

- [x] 1.1 Read bookmark files.
  - Goal: a pure function turns the bytes of a file into bookmarks with valid values, and tells what it left out.
  - Scope: the counterpart of `renderBookmarkFile` in the domain, and the character references, which it shares with the titles of pages.
  - Checks: a property that reads every export again; tables of odd files, such as missing quotes and end tags, other cases of names, and invalid values; the time for large files without a single valid tag, and for numbers with thousands of digits.
  - Execution: a second reviewer tries to lose a bookmark without a message, and to make the function slow.
- [x] 1.2 Remove the command `export`.
  - Scope: the program, the NixOS module, the test of the container, and the guide for operators. The function that writes the file stays.
  - Checks: the usage of the executable, and the workflow `nix`.
- [x] 1.3 Read and import all articles of a collection through the Store.
  - Goal: a link with the permissions can do both, each in one transaction.
  - Scope: the policy, the two operations, and their capabilities.
  - Checks: SQLite tests of stored URLs, the last free places, denied links, and failures in the middle and at the end; the lists of all operations in the tests.
  - Execution: a second reviewer tries to change a stored article, exceed the quota, store a part, or import without a permission.
- [x] 1.4 Offer the export and the form.
  - Scope: the routes, the larger request, the limit of transfers, the page with its messages, and the links to both.
  - Checks: tests of the application with a round trip, denied and unopened links, malformed, larger, slow, and cut-off requests, and parallel transfers; screenshots.
  - Execution: a second reviewer sends large requests without a link that permits an import.
- [x] 1.5 Let the reverse proxies pass on the larger request.
  - Scope: the configurations of nginx and Caddy, the NixOS module, and the guide for other proxies.
  - Checks: the workflow `nix` imports a file through each of them, and finds no temporary file and no larger limit at another address.

## 2. Exit

- [x] 2.1 Try the import with files of other programs, compare it with the specs, and archive the change.
  - Scope: files in the formats of Firefox, Chromium, and linkding; how long an import of 5,000 articles blocks others; the memory of two transfers.
  - Checks: `scripts/check.sh`.
  - Unverified, since everything ran on one machine:
    - real exports of Firefox, Chromium, and linkding, because the files in the tests only imitate them
    - real phones, and Safari
