# Tasks

These are outlined slices; before `/opsx:apply`, expand the next slice into bounded tasks as the project's task rules require.
Coordinate the Store and web interfaces on one feature branch; separate experiments must not both define the grant API.

## 1. Collection quota

- [ ] 1.1 Check the quota, which the Store receives with its host and which is 5,000 for now, inside the write transaction of an addition, with a failure of its own in the Store, the deltas for `application-store` and `protected-article-operations`, and the 409 of `design.md`; this comes first, because the links of the next slices let others add articles; verified by SQLite tests of two connections that compete for the last place and of a stored URL in a full collection, and by HTTP tests of the responses to an owner, an add-only holder, and a holder without AddArticles.
- [ ] 1.2 Read the quota from `ESELSOHR_COLLECTION_QUOTA`, with 5,000 as the default; verified by configuration tests that accept 1 and, unchanged, a number that doesn’t fit into 64 bits, that reject an empty value, zero, a sign, a leading zero, and a separator, and that get a chosen quota and the default from `loadConfig`, and by an SQLite test that the articles of a collection above a lowered quota can still be read, edited, and deleted, and that it accepts additions again once it is below the quota.

## 2. Bounded child issuance

- [ ] 2.1 Add the protected issuance operation with its sealed request, CSPRNG secret generation, and hash-only storage in one write transaction, and a page that shows the new URL once; verified by SQLite tests of permission, scope, deadline, and depth bounds, revocation racing issuance, and storage inspection for reusable secrets, and by HTTP tests that the URL appears only in the issuance response.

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
