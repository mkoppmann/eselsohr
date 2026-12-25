# Tasks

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

- [x] 3.1 Tell a holder what a new link can permit, and store a name with a link.
  - Goal: the forms of the next task offer the permissions about links only where they have an effect, and a link can have a name, because the link list of slice 5 otherwise can’t tell two links with the same settings apart; this comes first, because it changes what the Store returns and accepts.
  - Scope: the description of a grant without Delegate, InspectLinks, and RevokeLinks where they have no effect, and with the permissions that a link below it can have, again without these three where they have no effect; an optional name in the request for a link, with at most 100 characters and otherwise the rules of a title, which goes into the petname column; the field `name` of the form; several permissions in one field `permission`, separated by spaces; the deltas for `application-store`, `link-sharing`, `protected-article-operations`, and `web-interface`.
  - Non-goals: a page or form, and showing a name anywhere.
  - Likely files: `v2/src/Eselsohr/Capability.hs`, `v2/src/Eselsohr/Link.hs`, `v2/src/Eselsohr/Store.hs`, `v2/persistence/Eselsohr/Store/SQLite/Links.hs`, `v2/web/Eselsohr/Web/Form.hs`, `v2/test/`, `v2/test-sqlite/`, `v2/test-web/`.
  - Dependencies: 2.3.
  - Completion checks: `scripts/check.sh` with a property test that the policy decides about every operation alike with and without the omitted permissions, at each depth; tests that a child with the permissions that its parent’s description names has all of them in its own; SQLite tests that a name is stored with its link and that neither the description of this link nor the result of issuing it contains the name; tests of names at the limit of the length, of blank ones, which count as none, and of malformed or repeated ones, which give 400.
  - Security constraints: the description only omits permissions, so no check becomes weaker, and it tells a holder with Delegate no more about its depth than issuing links does.
  - Execution: no change to the manifests or the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.
- [x] 3.2 Add the page with the forms for links.
  - Goal: people who don’t know the model can share a collection or one article from a phone, and understand what the link allows before they create it.
  - Scope: a page at `GET /b/<bearer>/link` with the form for a link to share and, for the owner, the one for an own device, with the defaults of `design.md`; the same page for one article, which a button at each listed article opens; a button that opens it from the holder’s page; the choice of the permissions that a link of this scope could use; the way back to the same place in the list; shorter markup of the listed articles to make room for the new button; the deltas for `web-interface`, whose requirements about one page per bearer, about GET requests for the target of a form, and about query parameters change; the forms in `scripts/screenshots.js`; the status in `AGENTS.md`.
  - Non-goals: the permissions on the page of the new link, which 3.3 adds, and the link list.
  - Likely files: `v2/web/Eselsohr/Web/SharePage.hs`, new, `v2/web/Eselsohr/Web/`, `v2/test-web/`, `scripts/screenshots.js`.
  - Dependencies: 3.1.
  - Completion checks: `scripts/check.sh` with HTTP tests that submit the forms as the page shows them and find the defaults of both, a chosen lifetime, a presenting link that expires before the default, and a link that is denied exactly at its deadline; tests that each form offers only what the presenting grant can pass on, that a holder who can’t issue links sees neither the page nor a button, that a missing or malformed article never leads to a form for the collection, and that the page of 50 articles stays below its limit; screenshots; the review in browsers and with a screen reader that `page-design` used.
  - Security constraints: the form has no hidden value for anything that it also has a control for, and an article that can’t be found never widens the scope.
  - Execution: no change to the manifests except for the new modules, and none to the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` and `scripts/screenshots.js` passed; axe-core found no violation of WCAG level A or AA in Chromium, Firefox, and WebKitGTK; and Orca read the fields of both forms with their descriptions in Firefox and WebKitGTK. Safari and the screen readers of phones are untested.
- [x] 3.3 Show on the page of a new link what it permits.
  - Goal: the holder can check the link before passing it on.
  - Scope: the permissions in the words of the form, the scope, and the name on the page with the new URL; the delta for `web-interface`.
  - Non-goals: the title of the article, which the Store doesn’t return for a new link.
  - Likely files: `v2/web/Eselsohr/Web/LinkPage.hs`, `v2/web/Eselsohr/Web/SharePage.hs`, `v2/test-web/LinkPageTests.hs`.
  - Dependencies: 3.2.
  - Completion checks: `scripts/check.sh` with tests of each permission, of both scopes, of a link that permits nothing, and of a name with markup; screenshots.
  - Security constraints: the page shows the permissions, scope, and deadline that the Store returned, and only the name, which the Store doesn’t return, comes from the request.
  - Execution: no change to the manifests or the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` and `scripts/screenshots.js` passed; a test compares the page with the one that the new link opens, for all combinations of permissions; axe-core found no violation of WCAG level A or AA in Chromium, Firefox, and WebKitGTK; and Orca read the page in Firefox.
- [x] 3.4 Show the time left beside each deadline.
  - Goal: holders understand a deadline without converting it from UTC.
  - Scope: the time of the transaction in the result of every operation that returns a deadline, for a new link in the precision of its deadline; the time left on the holder’s page, on the page with the forms, and on the page of a new link; the deltas for `application-store` and `protected-article-operations`.
  - Non-goals: a clock for the web component, and a time that changes while the page is open.
  - Likely files: `v2/src/Eselsohr/Store.hs`, `v2/persistence/Eselsohr/Store/SQLite/Grants.hs`, `v2/persistence/Eselsohr/Store/SQLite/Links.hs`, `v2/web/Eselsohr/Web/`, `v2/test-web/`.
  - Dependencies: 3.3.
  - Completion checks: `scripts/check.sh` with unit tests on both sides of each change of unit and of the deadline, and HTTP tests with a fixed clock, one of them for a new link with the default lifetime and a clock finer than a microsecond; screenshots.
  - Security constraints: the time left is only shown, and the Store alone decides whether a link is valid.
  - Execution: no change to the manifests except for the new test module, and none to the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` and `scripts/screenshots.js` passed; axe-core found no violation of WCAG level A or AA in Chromium, Firefox, and WebKitGTK; and Orca read the time left in Firefox.

## 4. Add-only contribution

- [x] 4.1 Verify the links with which contributors only add articles.
  - Goal: the owner can collect articles from others who see nothing of the collection, neither themselves nor through links that they issue; this comes after slice 3, whose form already offers adding without reading.
  - Scope: a flow from the owner’s form through the page of a contributor to a link that the contributor issues; the comparison of the pages of a holder without ReadArticles, and of its submissions besides valid additions and permitted links, in an empty collection and in one with several pages; the contributor’s page after an addition in `scripts/screenshots.js`; the scenario in the delta for `link-sharing`.
  - Non-goals: a form, a page, or a stored purpose for contributors, and hiding that a collection is full.
  - Likely files: `v2/test-web/FlowTests.hs`, `v2/test-web/BearerPageTests.hs`, `v2/test-web/LinkPageTests.hs`, `scripts/screenshots.js`.
  - Dependencies: slices 1 and 3.
  - Completion checks: `scripts/check.sh` with HTTP tests that the contributor’s page has no other text than its receipt, deadline, form, and buttons, that the receipt is the same for a stored URL, whose article keeps its title, that these pages and responses are the same with and without articles, and that a contributor with Delegate can pass on adding, but not reading; screenshots.
  - Security constraints: the contents of the responses tell a contributor nothing about articles besides what `design.md` accepts.
  - Execution: no change to the manifests or the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` and `scripts/screenshots.js` passed.
  - Unverified: the times of the responses.

## 5. Descendant metadata and revocation

- [x] 5.1 List the links below a grant in a protected operation.
  - Goal: a holder with InspectLinks can get what the links below its own permit, before any page shows it.
  - Scope: a pure function that arranges the links as a tree and lets the policy decide about each of them; the query for the links below the presented grant, with their names, and with the titles of their articles only if this grant may read them; a Store capability of its own, whose result contains the time of its transaction; the deltas for `application-store`, `operation-policy`, `protected-article-operations`, and `link-sharing`.
  - Non-goals: a route or a page.
  - Likely files: `v2/src/Eselsohr/Authorization.hs`, `v2/src/Eselsohr/Store.hs`, `v2/persistence/Eselsohr/Store/SQLite/Descendants.hs` (new), `v2/persistence/Eselsohr/Store/SQLite/Internal/Authority.hs`, `v2/runtime/Eselsohr/Store/Runtime.hs`, `v2/test/`, `v2/test-sqlite/`.
  - Dependencies: 3.1.
  - Completion checks: `scripts/check.sh` with a property test that the arranged links are the subtree of the acting grant and that any other grant among them denies the whole result; SQLite tests that list one tree with the bearer of each of its grants, with expired links, each permission, and both scopes, that the title of an article appears only for a grant that may read it, that a grant that can’t inspect links and an expired or revoked one are denied before any link is loaded, that a malformed link fails every list that would contain it, also at a fifth level, and that a list with 999 links is complete.
  - Security constraints: a result contains no bearer, no hash, and nothing about the presented grant, its ancestors, or its siblings, not even an identifier.
  - Execution: no change to the manifests except for the new modules, and none to the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.
- [x] 5.2 Revoke a link in a protected operation.
  - Goal: a holder with RevokeLinks can end a link below its own together with everything below that link.
  - Scope: the policy check with the stored path of the selected link, and the deletion in the same write transaction; the result for a link that no longer exists; a Store capability of its own; the deltas for `application-store`, `operation-policy`, and `protected-article-operations`.
  - Non-goals: a route or a page, the revocation of the owner link, and undoing a revocation.
  - Likely files: as for 5.1.
  - Dependencies: 5.1, which adds the module.
  - Completion checks: `scripts/check.sh` with SQLite tests that a revocation removes exactly the subtree and changes no other grant or parent, that a holder can revoke neither its own link nor an ancestor, a sibling, or the owner link, also in place of a missing one, that a denied holder learns nothing about a link, of rollback after a failure and a cancellation, and with real connections and barriers, that an edit, an issuance, and a list that wait for the revocation are denied, and that those that began before it finish.
  - Security constraints: the policy decides with the path that this transaction has loaded, and only the selected link reaches the deletion.
  - Execution: no change to the manifests or the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.
- [x] 5.3 Show the list of links.
  - Goal: a holder sees what each link below its own allows, on a phone as well.
  - Scope: the page at `/b/<bearer>/links` with 50 links at a time, each with its name, permissions, scope, deadline, and time left, the link below which it was issued, and the number of links below it; the link to this page for a holder with InspectLinks; the delta for `web-interface`; the page in `scripts/screenshots.js`.
  - Non-goals: a filter, a search, and the revocation of 5.4.
  - Likely files: `v2/web/Eselsohr/Web/`, `v2/test-web/`, `scripts/screenshots.js`.
  - Dependencies: 5.1, and slice 3 with its texts for permissions, scopes, and the time left.
  - Completion checks: `scripts/check.sh` with HTTP tests that the list contains no bearer except the presented one, that a delegated holder finds no identifier or name of an ancestor, a sibling, or itself, that each permission and both scopes are named, that a title appears only for a holder who may read it, that a holder without InspectLinks finds no link to the list and receives its own page at the address, and of a list with several pages and the numbers before and after them; a check of the size of a page with 50 links; screenshots, and a walk with a keyboard and a screen reader.
  - Security constraints: the page shows only what the Store returned for this bearer.
  - Execution: no change to the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` and `scripts/screenshots.js` passed; axe-core found no violation of WCAG level A or AA in Chromium, Firefox, and WebKitGTK; and Orca read the entries in Firefox.
  - Unverified: Safari and the screen readers of phones.
- [x] 5.4 Revoke links from the list.
  - Goal: a holder ends links without the help of the operator, and an owner whose collection has no place for another link can make room.
  - Scope: the POST route for a revocation at the address of the list, its form at each listed link for a holder with RevokeLinks, which says how many links end with it and what a revocation can’t take back, and the redirect to the list; the sentence in the message about the limit of links that revoking others makes room; the delta for `web-interface`; the end of the sentence in `design.md` that revocation is still missing.
  - Non-goals: the selection of several links at once.
  - Likely files: as for 5.3.
  - Dependencies: 5.2 and 5.3.
  - Completion checks: `scripts/check.sh` with HTTP tests of a revocation and of its repetition, of the bearers of the revoked links afterward, of a holder without RevokeLinks, of its own link, an ancestor, a sibling, and the owner link, of a missing, repeated, or malformed identifier, and of a holder with RevokeLinks but without InspectLinks; screenshots of the form.
  - Security constraints: a denied revocation receives the invalid-link response for every well-formed identifier.
  - Execution: no change to the manifests or the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` and `scripts/screenshots.js` passed, the latter with a revocation in Chromium; axe-core found no violation of WCAG level A or AA in Chromium, Firefox, and WebKitGTK; and with the keyboard and Orca in Firefox, the form asked for its confirmation and revoked the link.
  - Unverified: Safari and the screen readers of phones.

## 6. Root-only collection deletion

- [x] 6.1 Delete a collection in a protected operation.
  - Goal: the owner can end every link to a collection and delete all its articles at once; this comes before the page, because it decides what the page can promise.
  - Scope: the policy check for the owner, and the deletion of all articles, grants, and permissions in the same write transaction; a Store capability of its own; the deltas for `application-store` and `protected-article-operations`.
  - Non-goals: a route or a page, and the removal of the file, which belongs to the cleanup of `add-offline-maintenance`.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Delete.hs` (new), `v2/src/Eselsohr/Store.hs`, `v2/runtime/Eselsohr/Store/Runtime.hs`, `v2/test-sqlite/`.
  - Dependencies: 5.2, whose tests supply the tree of grants.
  - Completion checks: `scripts/check.sh` with SQLite tests that only the owner of a tree of grants can delete the collection, that malformed rows and those that refer to nothing are deleted too, that the file stays intact with its identity and schema version, that every operation with every former bearer is denied afterward, and that no other operation of the owner removes the owner grant; with real connections and barriers, that every operation that waits for the deletion is denied, that those that began before finish, and that a connection that is open for the whole time keeps its file; and of rollback after a failure, a cancellation, and a blocked commit.
  - Security constraints: the policy decides in the transaction that deletes, and no database file is unlinked.
  - Execution: no change to the manifests except for the new modules, and none to the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.
- [x] 6.2 Let the owner delete the collection from a page.
  - Goal: the owner can do this without the operator, understands what it ends and what it doesn’t erase, and can’t do it by accident.
  - Scope: the page at `/b/<bearer>/delete-collection`, to which only the owner’s page leads; the POST request to the same address with the confirmation that the server requires; the redirect to the receipt at `/deleted/collection`; the text of the invalid-link page, which names a deletion as a possible reason; the deltas for `web-interface` and `collection-deletion`; the pages in `scripts/screenshots.js`; the status in `AGENTS.md`.
  - Non-goals: a time to undo the deletion, an export before it, and a name for the collection.
  - Likely files: `v2/web/Eselsohr/Web/`, `v2/test-web/`, `scripts/screenshots.js`.
  - Dependencies: 6.1, and 5.3 and 5.4, which change the same pages.
  - Completion checks: `scripts/check.sh` with HTTP tests that submit the form as the page shows it and follow the redirect, that every link of the collection receives the invalid-link response afterward, that a missing, repeated, or wrong confirmation deletes nothing, that a holder with every permission finds neither the page nor a link to it and is denied for every input, that a GET request deletes nothing, and that another collection is unchanged; screenshots, and a walk with a keyboard and a screen reader.
  - Security constraints: neither the receipt nor its address contains anything of the request, and no text claims that backups or copies are erased.
  - Execution: no change to the manifests except for the new modules, and none to the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` and `scripts/screenshots.js` passed, the latter with a deletion by keyboard in Chromium; axe-core found no violation of WCAG level A or AA in Chromium, Firefox, and WebKitGTK; and Orca read the page in Firefox, where the form asked for its confirmation, and announced the receipt.
  - Unverified: Safari and the screen readers of phones.

## 7. Review

- [x] 7.1 Review M7 in use and with fresh eyes.
  - Goal: the delta specs, the design, the code, and the tests agree, and the owner, a device, contributors, and a reader of one article complete their flows with HTML forms and without JavaScript.
  - Scope: the executable behind nginx with Chromium; races over HTTP between edits, additions, new links, revocations, and the deletion of the collection; a crash and a full disk during the deletion; the scenarios of the delta specs against the tests; fixes of what this finds.
  - Non-goals: the design of the pages, the quota, and the lists of articles, which a later health pass covers.
  - Likely files: `openspec/changes/add-link-sharing-and-owner-lifecycle/`.
  - Dependencies: slices 1 to 6.
  - Completion checks: `scripts/check.sh`; Offline; HLS; the races and flows above.
  - Security constraints: everything runs on local servers with invented articles.
  - Execution: no change to the manifests or the schema.
  - Verified on x86-64 Linux with GHC 9.12.5 and Cabal 3.16.1.0: `scripts/check.sh`, Offline, and `scripts/screenshots.js` passed, and HLS typechecked every file.
    In Chromium, the owner shared the collection with a device and a contributor, who passed adding on to another one, and one article with a reader; each of them saw and could do only what its link permits, and received the invalid-link page after a revocation or the deletion.
    Every scenario of the deltas for `link-sharing`, `web-interface`, and `collection-deletion` corresponds to a test, except the response that is lost after its commit.
    The pages say that a link works for everyone who has it, that nothing takes back what someone has read or copied, and that backups can still contain a deleted collection; the guide for operators follows in `add-offline-maintenance`.
    No request that began after the response to a revocation or a deletion succeeded, directly and through nginx, with HTTP/1.0 and HTTP/1.1 toward Eselsohr.
    Of several requests for the last free place, one received a link.
    After the server was killed at random moments of a deletion, the collection was whole or deleted, and its links worked or were denied accordingly.
    On a disk with too little space, the deletion failed without a change, and the pages stayed available.
  - Fixed: a link that can do nothing could still issue links, see 7.2.
  - Added to `design.md`: a deletion needs free space on the disk.
  - Unverified: a power loss during the deletion; Safari and the screen readers of phones; the races on macOS.
- [x] 7.2 Deny links to a holder whose own link can do nothing.
  - Goal: a link that can do nothing, as its issuer reads on the page that shows it, can’t use up the places for links either.
  - Scope: the check before a link is issued, which asks for a permission that has an effect besides those about links; the deltas for `link-sharing` and `web-interface`.
  - Non-goals: a check in the Store, which doesn’t judge the use of permissions, and the removal of such links that exist already.
  - Likely files: `v2/web/Eselsohr/Web/Page.hs`, `v2/test-web/LinkPageTests.hs`, `v2/test-web/LinksPageTests.hs`, `v2/test-web/PageTests.hs`.
  - Dependencies: 7.1, which found it.
  - Completion checks: `scripts/check.sh` with a test of the check for all permissions and both scopes, and an HTTP test that such a holder gets the invalid-link response for every scope and stores nothing.
  - Security constraints: the check only denies more, and the Store authorizes every request for a link as before.
  - Execution: no change to the manifests or the schema.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.
