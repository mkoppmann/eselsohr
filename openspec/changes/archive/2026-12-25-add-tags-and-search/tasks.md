# Tasks

One pull request each, in the order of the numbers.

## 1. Storage

- [x] 1.1 Store tags and folded titles.
  - Goal: the schema contains the tags and what the search needs; this comes first because the other tasks build on it.
  - Scope: tags in `Eselsohr.Article`, which an article has and a read returns; the table of tags with its index, the folded title, every statement that writes a title, and the deletion of the collection.
  - Non-goals: an operation that changes tags, and any visible change.
  - Likely files: `v2/src/Eselsohr/Article.hs`, `v2/persistence/Eselsohr/Store/SQLite/Schema.hs`, `v2/persistence/Eselsohr/Store/SQLite/Codec.hs`, `v2/persistence/Eselsohr/Store/SQLite/Articles.hs`, `v2/persistence/Eselsohr/Store/SQLite/Delete.hs`, `v2/test/`, `v2/test-sqlite/`.
  - Dependencies: none.
  - Completion checks: `scripts/check.sh` with properties that rendered tags are read back unchanged and that lower case is stable; SQLite tests that every read returns the tags of each article and no others, that the schema rejects repeated tags and those with a comma, that other malformed tags and too many of them are corruption, that the deletion of an article removes its tags and that of the collection every row, and that an addition and a title change keep the folded title up to date; the time of a page and of an addition before and after the change, for a full collection.
  - Security constraints: an addition writes no row for tags, so the time of its commit tells an add-only holder no more than before.
  - Execution: changes the schema, so no other pull request may do so at the same time; tell whoever works on `add-offline-maintenance` once it is merged.
  - Verified on x86-64 Linux: `scripts/check.sh` passed, and additions took as long as before the change for a new and for a stored URL.

## 2. Editing

- [x] 2.1 Show the tags of an article.
  - Goal: everyone who may read an article sees its tags, and whoever shares it knows this; the page has room for the field of the next task.
  - Scope: the tags of each listed article; the words for ReadArticles on every page that describes a link; markup that the page can do without, such as `noopener` beside `noreferrer`.
  - Non-goals: a change of tags, and links at them.
  - Likely files: `v2/web/Eselsohr/Web/Page.hs`, `v2/web/Eselsohr/Web/Wording.hs`, `v2/web/Eselsohr/Web/Style.hs`, `v2/test-web/`, `scripts/screenshots.js`.
  - Dependencies: 1.1, and the review of `add-link-sharing-and-owner-lifecycle`.
  - Completion checks: `scripts/check.sh` with HTTP tests of the tags for each kind of holder, and of tags with markup and with characters that reverse the direction; the size of a page of 50 articles before and after; screenshots on a phone and a desktop.
  - Security constraints: a holder without ReadArticles sees no tag; a tag never changes how the text around it is shown.
  - Verified on x86-64 Linux: `scripts/check.sh` and `node scripts/screenshots.js` passed.
- [x] 2.2 Add a permission to change tags.
  - Goal: a link can allow changing tags without allowing changes to titles.
  - Scope: ChangeTags in the grants, the operation policy, the schema, and the codec; its value and its words on every page that offers or describes permissions.
  - Non-goals: the edit itself, so the permission has no effect yet.
  - Likely files: `v2/src/Eselsohr/Capability.hs`, `v2/src/Eselsohr/Authorization.hs`, `v2/persistence/Eselsohr/Store/SQLite/`, `v2/web/Eselsohr/Web/Form.hs`, `v2/web/Eselsohr/Web/Wording.hs`, `v2/test/`, `v2/test-sqlite/`, `v2/test-web/`, `scripts/screenshots.js`.
  - Dependencies: none.
  - Completion checks: `scripts/check.sh` with the properties of grants and the table of the policy over all 512 sets of permissions, a stored grant with every permission, and one with an unknown permission beside them; screenshots of the form for links.
  - Security constraints: no existing permission implies the new one, and a link never gets it from a holder without it.
  - Execution: changes the schema and the stored grant of every owner, so no other pull request may change the schema at the same time.
  - Verified on x86-64 Linux: `scripts/check.sh` and `node scripts/screenshots.js` passed.
- [x] 2.3 Edit the tags in the form for the title.
  - Goal: a holder can organize articles, even before the filter exists.
  - Scope: the edit of the title, the tags, or both as one operation in the adapter, the Store, and the runtime; the field and its message; a form with only the fields that the holder may change.
  - Non-goals: the filter, and tags in the add form.
  - Likely files: `v2/src/Eselsohr/Store.hs`, `v2/persistence/Eselsohr/Store/SQLite/Articles.hs`, `v2/runtime/Eselsohr/Store/Runtime.hs`, `v2/web/Eselsohr/Web/Form.hs`, `v2/web/Eselsohr/Web/Handler.hs`, `v2/web/Eselsohr/Web/Page.hs`, `v2/web/Eselsohr/Web/Wording.hs`, `v2/test-sqlite/TitleTests.hs`, `v2/test-web/`, `scripts/screenshots.js`.
  - Dependencies: 2.1 and 2.2.
  - Completion checks: `scripts/check.sh` with SQLite tests of changed tags with and without another title, of a no-op, a conflict, the last revision, and a cancellation between the statements; HTTP tests of valid, invalid, and stale tags, for grants with and without each permission and for one article; the size of a page of 50 articles with two tags each; screenshots on a phone and a desktop.
  - Security constraints: a holder who may not change everything that an edit names receives the same response for valid and invalid values, and nothing is changed.
  - Execution: a second reviewer tries to change or read tags without the permission.
  - Verified on x86-64 Linux: `scripts/check.sh` and `node scripts/screenshots.js` passed.

## 3. Filter

- [x] 3.1 Select the articles with a tag in the database.
  - Goal: a listing limited to a tag, and the tags in use; its page follows separately, so that both stay reviewable.
  - Scope: the tag in the view, the steps by which a listing finds a named article, the number of all articles of the collection, and the most used tags in `Eselsohr.Listing`, the adapter, and `ListingModel`; the callers pass no tag yet.
  - Non-goals: the searched text, which slice 4 adds at the same places.
  - Likely files: `v2/src/Eselsohr/Listing.hs`, `v2/persistence/Eselsohr/Store/SQLite/Articles.hs`, `v2/test-support/ListingModel.hs`, `v2/test-sqlite/ListingTests.hs`.
  - Dependencies: 1.1.
  - Completion checks: `scripts/check.sh` with the properties of `ListingTests` over collections with tags, for every list with and without a tag; tests of a tag that no article has, of more than 200 tags in use, and of a named article that lost its tag; the time of a page for a full collection with ten tags for each article.
  - Security constraints: a denied listing runs no query on the tags, and a grant for one article never receives the tags in use.
  - Verified on x86-64 Linux: `scripts/check.sh` passed, and a page of a full collection with ten tags for each article took about 8 ms longer than before, for the tags in use.
- [x] 3.2 Filter the list on the page.
  - Goal: the holder of a large collection sees one topic at a time.
  - Scope: the form with the tags in use, the tag in the address, in the actions of forms, and in redirects, the messages about the filter, and the title of the page; the number on the page that deletes the collection, the message about an empty one, and the fold of the add form, which must not depend on the filter; the deltas for `web-interface`.
  - Non-goals: the search field, which slice 4 adds to the same form.
  - Likely files: `v2/web/Eselsohr/Web/View.hs`, `v2/web/Eselsohr/Web/Page.hs`, `v2/web/Eselsohr/Web/Handler.hs`, `v2/web/Eselsohr/Web/Answer.hs`, `v2/web/Eselsohr/Web/Style.hs`, `v2/test-web/`, `scripts/screenshots.js`.
  - Dependencies: 2.3, 3.1, and the archived `add-link-sharing-and-owner-lifecycle`, whose deltas change the same requirements of `web-interface`.
  - Completion checks: `scripts/check.sh` with properties that an address gives back every view, also with tags that contain `&`, `#`, `%`, `+`, and emoji; HTTP tests of each form and redirect from a filtered list, of a tag without articles and one that is not among the most used, of malformed tags in the address, and of holders without ReadArticles or for one article, whose page doesn’t depend on the tag; the size of a page of 50 articles from a filtered list; screenshots on a phone and a desktop.
  - Security constraints: a redirect contains the tag only in the form that the server renders; the page of an add-only holder is byte for byte the same with a tag in its address.
  - Verified on x86-64 Linux: `scripts/check.sh` and `node scripts/screenshots.js` passed.

## 4. Search

- [x] 4.1 Find the articles that contain a text in the database.
  - Goal: a listing limited to a searched text, alone or beside a tag; its field on the page follows separately, so that both stay reviewable.
  - Scope: the normalized text and the limits of a view in `Eselsohr.Listing`, the comparison in the statements of a listing, and `ListingModel`; the callers pass no text yet.
  - Non-goals: any visible change, and an index for the search.
  - Likely files: `v2/src/Eselsohr/Listing.hs`, `v2/persistence/Eselsohr/Store/SQLite/Articles.hs`, `v2/test-support/ListingModel.hs`, `v2/test/Values.hs`, `v2/test-sqlite/ListingTests.hs`.
  - Dependencies: 1.1 and 3.1.
  - Completion checks: `scripts/check.sh` with properties that compare every list and focus with a search in Haskell, over collections with titles beyond ASCII, with and without a tag; texts with characters that have a meaning in SQL and in patterns, that are too long, or that show nothing; the end of the searched part of a URL; the time of a page for the slowest search in a full collection, with a named article and beside additions, compared with a page without a search.
  - Security constraints: a denied listing compares no article; the text reaches SQLite only as a parameter.
  - Verified on x86-64 Linux: `scripts/check.sh` passed, and the times stand in `design.md`.
- [x] 4.2 Search on the page.
  - Goal: a reader finds a known article without paging through the list, also on a phone.
  - Scope: the field in the form of the filter, which every collection with articles now has; the text in the address, in the actions of forms, and in redirects; the message about the limits, the one about a list without matches, and the title of the page; the delta for the size of a page.
  - Non-goals: a search from the page of one article, from the form for links, or from an add-only link; marking the found text in titles.
  - Likely files: `v2/web/Eselsohr/Web/View.hs`, `v2/web/Eselsohr/Web/Page.hs`, `v2/web/Eselsohr/Web/Style.hs`, `v2/test-web/`, `scripts/screenshots.js`.
  - Dependencies: 3.2 and 4.1.
  - Completion checks: `scripts/check.sh` with properties that an address gives back every view with a text, also one that contains `&`, `#`, `%`, `+`, quotes, and emoji; HTTP tests of each form and redirect from a found list, of malformed texts in the address, and of holders without ReadArticles or for one article, whose page doesn’t depend on the text; the size of a page of 50 articles with a tag and a text; screenshots on a phone, also with text at 200%, and on a desktop.
  - Security constraints: a redirect contains the text only in the form that the server renders; the page of an add-only holder is byte for byte the same with a text in its address; the text is escaped, and its characters don’t change how the rest of the page is shown.
  - Verified on x86-64 Linux: `scripts/check.sh` and `node scripts/screenshots.js` passed.

## 5. Review

- [x] 5.1 Review the finished pages on a narrow screen, with text at 200%, with a keyboard, and with a screen reader, compare the time of a page with the state before this change, sync the specs, and archive the change.
  - Found and fixed: Firefox and WebKit cut off the tags of an article that didn’t fit on one line, and a long tag in the list of tags widened the page in WebKit; `scripts/screenshots.js` only looks at Chromium.
  - Added to the deltas: the query parameters of a bearer URL in `web-interface`, tags and searched texts in `page-design`, and what else no longer matched, such as the deletion of tags with the collection.
  - Verified on x86-64 Linux: `scripts/check.sh` and `node scripts/screenshots.js` passed; every page with tags or a search in Chromium, Firefox, and WebKit at 320 pixels, also with text at 200%, and in Chromium and Firefox with forced colors; the search, the choice of a tag, and the form for tags in Firefox and WebKit with the keyboard and the screen reader Orca.
  - Verified: compared with the state before this change, the first page of a full collection took about 1 ms longer without tags, and about 7 ms longer with ten tags for each article.
  - Unverified: Safari, real phones, and other screen readers.
