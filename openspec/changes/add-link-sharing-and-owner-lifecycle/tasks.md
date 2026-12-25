# Tasks

Slices 3 to 7 are outlined; before `/opsx:apply`, expand the next slice into bounded tasks as the project's task rules require.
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

- [x] 2.1 Index the parents and scopes of grants.
  - Goal: deleting an article or a grant finds the grants that go with it without reading all grants for each one that it removes; this comes first, because the next task lets the number of grants grow.
  - Scope: an index on `parent_id` and one on `scope_article_id` in the schema, which keeps version 1.
  - Non-goals: a migration of collections that exist already, whose consequences `design.md` states.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Schema.hs`, `v2/test-sqlite/SchemaTests.hs`.
  - Dependencies: none.
  - Completion checks: `scripts/check.sh` with an SQLite test that each foreign key of the schema has an index that starts with its column.
  - Security constraints: none, since an index changes no result.
  - Execution: changes the schema, so no other open pull request may change it.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.
- [x] 2.2 Issue a child link in a protected operation.
  - Goal: a holder with Delegate can get a new bearer that never carries more than its own link, before any page offers this.
  - Scope: a pure function that proposes the child from the request, the acting grant, and the time; the policy check of the whole proposed chain; the identifier, the secret, and the hash in the write transaction; the limit on the number of links, with its open decision; a Store capability of its own for issuing, whose results are the new bearer with its deadline, a missing article, and a reached limit; the deltas for `application-store` and `protected-article-operations`.
  - Non-goals: a route or a page, petnames, and the defaults of slice 3.
  - Likely files: `v2/src/Eselsohr/Link.hs` and `v2/persistence/Eselsohr/Store/SQLite/Links.hs`, both new, `v2/persistence/Eselsohr/Store/SQLite/Internal/Authority.hs`, `v2/src/Eselsohr/Store.hs`, `v2/runtime/Eselsohr/Store/Runtime.hs`, `v2/test/`, `v2/test-sqlite/`.
  - Dependencies: 2.1.
  - Completion checks: `scripts/check.sh` with property tests that the policy accepts a proposed child exactly if the acting grant has Delegate, is above the last depth, and covers the permissions and the scope, and that no child outlives its parent; SQLite tests of each bound with stored grants, of a revocation and an expiration while the issuance waits for the write lock, of a missing article, of a number of links below and at the limit of the owner and of other holders, of two connections that compete for the last place, of a full collection, which denies a request beyond the presenting link and doesn’t tell whether an article exists, of rollback after a failure and a cancellation, and of the database file and its journal, which contain neither the secret nor the bearer.
  - Security constraints: the caller chooses neither the parent, the depth, the identifier, the deadline, nor the secret; whatever it requests, the policy decides about exactly the grant that is stored.
  - Execution: no change to the manifests except for the new modules, and none to the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.
- [x] 2.3 Show a new link once.
  - Goal: a request with a bearer and the chosen values issues a link and shows its URL in the response, and nowhere else.
  - Scope: the POST route `/b/<bearer>/link` with a repeated field for the permissions, one for the scope, which contains either `collection` or the identifier of an article, and one for the days; the page with the URL, formed from the public origin, and its deadline; 409 with the holder’s page and a message for a missing article and for a reached limit; the delta for `web-interface`; the new page in `scripts/screenshots.js`.
  - Non-goals: the forms that send this request, which slice 3 adds together with their defaults.
  - Likely files: `v2/web/Eselsohr/Web/`, `v2/app/Main.hs`, `v2/test-web/`, `scripts/screenshots.js`.
  - Dependencies: 2.2.
  - Completion checks: `scripts/check.sh` with HTTP tests that the new link opens the page of its grant, that no other response and no operator message contains it, that each request beyond the presenting link gives the invalid-link response and stores nothing, that a missing, repeated, or malformed scope or lifetime and an unknown permission give 400 instead of a default, while no permission at all is a valid choice, and that a foreign Host header doesn’t change the URL; screenshots of the page.
  - Security constraints: a missing scope or lifetime never counts as the whole collection or the longest lifetime.
  - Execution: no change to the manifests except for the new modules, and none to the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` passed, and `scripts/screenshots.js` issued a link in Chromium, followed it, and saw the article that it reads.

## 3. Links for own devices and links to share

- [ ] 3.1 Offer the owner a form for a link to a device, which defaults to 90 days and no link permissions, and every holder who may issue links a form for a link to share, which defaults to seven days, and decide how a grant at depth four learns that its Delegate, InspectLinks, and RevokeLinks have no effect, since its description names them but not its depth; accept an optional petname with a limited length, because the link list otherwise can’t tell two links with the same settings apart; verified by Test at both defaults, at a chosen lifetime, with a presenting link that expires before the default, and at deadline equality.
- [ ] 3.2 Show the time left beside the deadline on the holder’s page and wherever the previous tasks show one, computed from the time of the transaction, which every operation that returns a deadline returns as well, with the deltas for `application-store` and `protected-article-operations`; verified by unit tests on both sides of each change of unit and of the deadline, and by HTTP tests with a fixed clock, one of them for a new link with the default lifetime.

## 4. Add-only contribution

- [ ] 4.1 Let the owner issue add-only links and run the contribution flow through the existing add-only receipt; verified by HTTP tests that the contributor cannot list articles, sees no titles, counts, or details, and cannot issue a child with Read.

## 5. Descendant metadata and revocation

- [ ] 5.1 Add descendant link inspection for holders with InspectLinks, with the permissions, scope, deadline, and time left of each link and the link below which it was issued, including expired descendants and the owner’s root metadata; verified by tests that lists contain no bearer URLs and no ancestor, sibling, or self grants for delegated holders, that they name each of the eight permissions and both scopes, and that the title of an article appears only for a holder who may read it.
- [ ] 5.2 Add transactional subtree revocation for holders with RevokeLinks, and let the message about the limit of links tell that revoking others makes room; verified by SQLite tests with barriers showing that operations authorized after revocation commits fail while earlier ones may finish, that parents never change, and that the root cannot be revoked, and by HTTP tests of denied revocation attempts.

## 6. Root-only collection deletion

- [ ] 6.1 Add owner-only collection deletion, which removes all articles and grants in one transaction, through an explicit POST route with a receipt independent of the owner URL; verified by race tests with real connections showing that no bearer authorizes after deletion commits and no live database is unlinked, by tests of rollback after a failure and a cancellation, and by HTTP tests that delegated holders with every permission are denied.

## 7. Review

- [ ] 7.1 Review M7 with end-to-end owner, delegate, and contributor flows through HTML forms, negative paths, and races with real transactions and HTTP boundaries, and the stated limits of revocation, copying, and backups; run Build, Test, Version, Offline, Quality, HLS, and Diff checks, and record unverified platforms and cases.
