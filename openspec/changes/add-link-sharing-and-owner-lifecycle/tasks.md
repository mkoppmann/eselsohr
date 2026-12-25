# Tasks

Slices 2 to 7 are outlined; before `/opsx:apply`, expand the next slice into bounded tasks as the project's task rules require.
Coordinate the Store and web interfaces on one feature branch; separate experiments must not both define the grant API.

## 1. Collection quota

- [x] 1.1 Reject additions to a full collection.
  - Goal: additions can neither fill the disk nor slow down the pages of a collection without a limit; this comes first, because the links of the next slices let others add articles.
  - Scope: the count in the write transaction of an addition, after the authorization and before the insertion; the quota in the `CollectionHost`, which the executable sets to 5,000 for now; the result in the Store; the 409 of `design.md` with its message above the fields; the deltas for `application-store` and `protected-article-operations`.
  - Non-goals: the variable of 1.2, and a limit on links, which 2.2 decides.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Articles.hs`, `v2/runtime/Eselsohr/Store/Runtime/Host.hs`, `v2/src/Eselsohr/Store.hs`, `v2/web/Eselsohr/Web/`, `v2/app/Main.hs`, `v2/test-sqlite/AddTests.hs`, `v2/test-web/AdditionTests.hs`.
  - Dependencies: `add-manual-bookmark-web`; `add-page-design` changes the same pages at the same time, so changes to them stay small.
  - Completion checks: `scripts/check.sh` with SQLite tests of a quota below, at, and above the number of articles, of one that doesn’t fit into 64 bits, of a new and a stored URL in a full collection, which both write nothing, of two connections that compete for the last place, of an addition after a deletion, and of a grant without AddArticles, which is denied before the count; HTTP tests of the responses to the owner, an add-only holder, and a holder without AddArticles; screenshots of the message.
  - Security constraints: in a full collection, the response to a stored URL differs from that to a new one only in the submitted values, whatever the holder may read.
  - Execution: no change to the manifests or the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` passed, and Chromium showed the message with the submitted values, from a build with a smaller quota.
  - Unverified: a collection that was filled up to 5,000 articles through the forms.
- [x] 1.2 Let the operator set the quota.
  - Goal: the operator can adapt the limit to the machine and to the owners.
  - Scope: `ESELSOHR_COLLECTION_QUOTA` in `Eselsohr.Config`, with 5,000 as the default, and its way into the `CollectionHost`; a full collection in `scripts/screenshots.js`.
  - Non-goals: a quota for each collection, and an upper bound.
  - Likely files: `v2/web/Eselsohr/Config.hs`, `v2/app/Main.hs`, `v2/test-web/ConfigTests.hs`, `v2/test-web/ExecutableTests.hs`, `v2/test-sqlite/RuntimeTests.hs`.
  - Dependencies: 1.1.
  - Completion checks: `scripts/check.sh` with configuration tests that accept 1 and, unchanged, a number that doesn’t fit into 64 bits, that reject an empty value, zero, a sign, a leading zero, and a separator, and that get a chosen quota and the default from `loadConfig`; a test that the started server uses the variable; an SQLite test that the articles of a collection above a lowered quota can still be read, edited, and deleted, and that it accepts additions again once it is below the quota.
  - Security constraints: a malformed value stops the command instead of selecting the default.
  - Execution: no change to the manifests or the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` and `scripts/screenshots.js` passed.

## 2. Bounded child issuance

- [ ] 2.1 Add an index for `parent_id` and one for `scope_article_id` to the schema, before links can be issued, since the deletion of an article or a grant otherwise reads all grants for each one that it removes; verified by an SQLite test that each foreign key of the schema has an index that starts with its column.
- [ ] 2.2 Add the protected issuance operation with its sealed request, CSPRNG secret generation, and hash-only storage in one write transaction, and a page that shows the new URL once, and decide whether the number of links needs a limit like the articles; verified by SQLite tests of permission, scope, deadline, and depth bounds, revocation racing issuance, and storage inspection for reusable secrets, and by HTTP tests that the URL appears only in the issuance response.

## 3. Links for own devices and links to share

- [ ] 3.1 Offer the owner a form for a link to a device, which defaults to 90 days and no link permissions, and every holder with Delegate a form for a link to share, which defaults to seven days; verified by Test at both defaults, at a chosen lifetime, with a presenting link that expires before the default, and at deadline equality.
- [ ] 3.2 Show the time left beside the deadline on the holder’s page and wherever the previous tasks show one, computed from the time of the transaction, which every operation that returns a deadline returns as well, with the deltas for `application-store` and `protected-article-operations`; verified by unit tests on both sides of each change of unit and of the deadline, and by HTTP tests with a fixed clock, one of them for a new link with the default lifetime.

## 4. Add-only contribution

- [ ] 4.1 Let the owner issue add-only links and run the contribution flow through the existing add-only receipt; verified by HTTP tests that the contributor cannot list articles, sees no titles, counts, or details, and cannot issue a child with Read.

## 5. Descendant metadata and revocation

- [ ] 5.1 Add descendant link inspection for holders with InspectLinks, with the permissions, scope, deadline, and time left of each link, including expired descendants and the owner’s root metadata; verified by tests that lists contain no bearer URLs and no ancestor, sibling, or self grants for delegated holders, that they name each of the eight permissions and both scopes, and that the title of an article appears only for a holder who may read it.
- [ ] 5.2 Add transactional subtree revocation for holders with RevokeLinks; verified by SQLite tests with barriers showing that operations authorized after revocation commits fail while earlier ones may finish, that parents never change, and that the root cannot be revoked, and by HTTP tests of denied revocation attempts.

## 6. Root-only collection deletion

- [ ] 6.1 Add owner-only collection deletion, which removes all articles and grants in one transaction, through an explicit POST route with a receipt independent of the owner URL; verified by race tests with real connections showing that no bearer authorizes after deletion commits and no live database is unlinked, by tests of rollback after a failure and a cancellation, and by HTTP tests that delegated holders with every permission are denied.

## 7. Review

- [ ] 7.1 Review M7 with end-to-end owner, delegate, and contributor flows through HTML forms, negative paths, and races with real transactions and HTTP boundaries, and the stated limits of revocation, copying, and backups; run Build, Test, Version, Offline, Quality, HLS, and Diff checks, and record unverified platforms and cases.
