# Tasks

One pull request each, in this order, before the first task of `add-link-sharing-and-owner-lifecycle` that issues links.

## 1. Reads

- [x] 1.1 Validate the articles of a read after its transaction.
  - Goal: a read no longer delays other connections while it validates what it has loaded; this comes first, because it changes no interface.
  - Scope: `readArticles` and `selectArticles` in the SQLite adapter.
  - Likely files: `v2/persistence/Eselsohr/Store/SQLite/Articles.hs`, `v2/test-sqlite/ReadTests.hs`.
  - Dependencies: none.
  - Completion checks: `scripts/check.sh` with a test in which a read finds a malformed article and its transaction has nevertheless been committed.
  - Security constraints: the authorization stays in the transaction of the queries, and a malformed article still fails the whole read.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.
- [x] 1.2 Select one page in the database.
  - Goal: a protected read that loads only the articles of a page; its callers follow separately, because task 2.2 of `add-page-design` changes the pages as well.
  - Scope: `Eselsohr.Listing` with the view, the focus, the listing, and the arithmetic of the pages; `listArticles` in the SQLite adapter, beside the read of a whole collection.
  - Non-goals: the interface of the Store, the runtime, and the web component.
  - Likely files: `v2/src/Eselsohr/Listing.hs`, `v2/persistence/Eselsohr/Store/SQLite/Articles.hs`, `v2/eselsohr-v2.cabal`, `v2/test-sqlite/ListingTests.hs`.
  - Dependencies: 1.1.
  - Completion checks: `scripts/check.sh` with properties that compare every page of generated collections, also with equal times, and the page of an article with a filter and a sort in Haskell; tests of a focus that is not stored, of page numbers outside of the list, of malformed articles on and outside of the page, of grants without ReadArticles or for one article, of two requests that are checked before one of them runs, and of a change between two reads.
  - Security constraints: the filter, the page number, and the focus only reach SQLite as parameters, and a denied listing runs no query on the articles.
  - Execution: owns the manifests.
  - Verified on x86-64 Linux: `scripts/check.sh` passed.
- [x] 1.3 Use this read for the pages.
  - Goal: a page loads and checks only its own articles and those beside them.
  - Scope: `readArticle` and `listArticles` in the Store and the runtime, instead of the read of a whole collection; `showPage`, the page function, and what remains of `Eselsohr.Web.View`; the designs of `add-page-design` and `add-link-sharing-and-owner-lifecycle`.
  - Non-goals: any visible change.
  - Likely files: `v2/web/Eselsohr/Web/`, `v2/src/Eselsohr/Store.hs`, `v2/runtime/Eselsohr/Store/Runtime.hs`, `v2/persistence/Eselsohr/Store/SQLite/Articles.hs`, `v2/test/`, `v2/test-web/`, `v2/test-sqlite/`.
  - Dependencies: 1.2, and 2.2 of `add-page-design`.
  - Completion checks: `scripts/check.sh` and `scripts/screenshots.js`; the responses to the same requests before and after the change are identical, for an owner, a reader, an add-only holder, and a holder of one article.
  - Security constraints: a page without ReadArticles still reads no article.
  - Verified on x86-64 Linux: `scripts/check.sh` and `scripts/screenshots.js` passed, and random requests from holders of these and other grants to collections of up to 151 articles received identical responses before and after the change.

## 2. Review

- [x] 2.1 Compare the time of a page and of an addition during page loads with the state before this change, for a full collection, sync the specs, and archive the change.
  - Measured on x86-64 Linux with 5,000 articles: with URLs of 60 characters, a page took 0.01 instead of 0.07 seconds, and with 8,100 characters, 0.1 instead of 6.
  - While 16 clients loaded pages without a pause, every addition succeeded, for both lengths of the URLs; before, half of them failed with the short ones, and with the long ones, two clients were enough to make all of them fail.
