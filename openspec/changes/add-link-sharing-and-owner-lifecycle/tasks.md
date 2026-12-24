# Tasks

These are outlined slices; before `/opsx:apply`, expand the next slice into bounded tasks as the project's task rules require.
Coordinate the Store and web interfaces on one feature branch; separate experiments must not both define the grant API.

## 1. Collection quota

- [ ] 1.1 Check the quota, whose size is an [open decision](../../decisions/collection-quota.md), inside the write transaction of an addition, with a failure of its own in the Store, the deltas for `application-store` and `protected-article-operations`, and the 409 of `design.md`; this comes first, because the links of the next slices let others add articles; verified by SQLite tests of two connections that compete for the last place and of a stored URL in a full collection, and by HTTP tests of the responses to an owner, an add-only holder, and a holder without AddArticles.

## 2. Bounded child issuance

- [ ] 2.1 Add the protected issuance operation with its sealed request, CSPRNG secret generation, and hash-only storage in one write transaction, and a page that shows the new URL once; verified by SQLite tests of permission, scope, deadline, and depth bounds, revocation racing issuance, and storage inspection for reusable secrets, and by HTTP tests that the URL appears only in the issuance response.

## 3. Links for own devices and links to share

- [ ] 3.1 Offer the owner a form for a link to a device, which defaults to 90 days and no link permissions, and every holder with Delegate a form for a link to share, which defaults to seven days; verified by Test at both defaults, at a chosen lifetime, with a presenting link that expires before the default, and at deadline equality.

## 4. Add-only contribution

- [ ] 4.1 Let the owner issue add-only links and run the contribution flow through the existing add-only receipt; verified by HTTP tests that the contributor cannot list articles, sees no titles, counts, or details, and cannot issue a child with Read.

## 5. Descendant metadata and revocation

- [ ] 5.1 Add descendant link inspection for holders with InspectLinks, including expired descendants and the owner's root metadata; verified by tests that lists contain no bearer URLs and no ancestor, sibling, or self grants for delegated holders.
- [ ] 5.2 Add transactional subtree revocation for holders with RevokeLinks; verified by SQLite tests with barriers showing that operations authorized after revocation commits fail while earlier ones may finish, that parents never change, and that the root cannot be revoked, and by HTTP tests of denied revocation attempts.

## 6. Deletion contract

- [ ] 6.1 Settle D5 in a Plan pass comparing the tombstone and drain-and-delete lifecycles, including retention, cleanup, and any schema change, and record the author's approval in `design.md`; no deletion code before approval.

## 7. Root-only collection deletion

- [ ] 7.1 After D5 is approved, add owner-only collection deletion through an explicit POST route with a receipt independent of the owner URL; verified by race tests with real connections showing that no bearer authorizes after deletion commits and no live database is unlinked, and by HTTP tests that delegated holders with every permission are denied.

## 8. Review

- [ ] 8.1 Review M7 with end-to-end owner, delegate, and contributor flows through HTML forms, negative paths, and races with real transactions and HTTP boundaries, and the stated limits of revocation, copying, and backups; run Build, Test, Version, Offline, Quality, HLS, and Diff checks, and record unverified platforms and cases.
