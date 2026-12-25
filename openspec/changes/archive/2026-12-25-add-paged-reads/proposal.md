# Proposal

## Why

A page lists 50 articles, but the Store reads and checks the whole collection for it.
The design of the pages accepted this, since it kept the filter, the order, and the counts in one pure function.
Before links let others add articles, the Store should load and check only the articles that a page needs, and no longer everything the collection stores.

This change has no number among the milestones and comes before the links of `add-link-sharing-and-owner-lifecycle`.

## What Changes

- Validate the articles of a read after its transaction has ended, so that this delays no other connection.
- Let the database select the articles of one page, and count the others.
- Offer the Store’s readers a page of the collection or one article, and no longer the whole collection.
- Fail a page only for a malformed article that it needs, instead of for any in the collection.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `application-store`: readers list a page of the collection, with the number of its articles and pages.
- `protected-article-operations`: what a read returns, which malformed articles fail it, and when it validates them.
- `web-interface`: a corrupt article fails the pages that need it, and no longer every page of its collection.

## Non-goals

- A visible change: the contents, the addresses, and the forms of the pages stay the same.
- A change of the schema, a search, or a page size that the caller chooses.

## Dependencies and approval gates

The pages use the new reads once task 2.2 of `add-page-design` is merged, because both change the same modules.
No approval gate is open: D3 applies, so each new read has a sealed request of its own.

## Impact

- A new pure module for views and listings in the public library; `Eselsohr.Store`, the SQLite adapter, and the runtime.
- `Eselsohr.Web.View` keeps only the addresses of views, and the page function receives a listing or the one article of the grant instead of a list of all articles.
- The designs of `add-page-design` and `add-link-sharing-and-owner-lifecycle` name the cost of reading a whole collection and change with it.
