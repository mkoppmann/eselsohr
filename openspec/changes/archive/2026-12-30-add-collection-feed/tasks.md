# Tasks

One pull request with a commit for each task.

## 1. Feed

- [x] 1.1 Add a start page.
  - Goal: the address of the server, which a feed names as its website, doesn’t say that a link is invalid.
  - Scope: a public page and its route.
  - Checks: HTTP tests of the page and the route table.
- [x] 1.2 Serve the feed.
  - Goal: a feed reader can follow a link that only reads, and learns nothing else.
  - Scope: the route, `Eselsohr.Web.Feed`, the condition in `Eselsohr.Web.Offer`, the `ETag`, the entry about the end, `docs/security-model.md`, and `docs/architecture.md`.
  - Non-goals: links on the pages.
  - Checks: HTTP tests of the scenarios in the deltas, and of every other kind of link; a property over titles and tags with any permitted character.
  - Execution: a second reviewer tries to get a feed with another link, to break the XML, and to find an identifier or a secret in a feed.
- [x] 1.3 Show the feed on the pages.
  - Goal: people find the feed, and know what a feed reader gets.
  - Scope: the link on the page and in its head, and the sentences beside it.
  - Checks: HTTP tests of the delta for `web-interface`; screenshots.
- [x] 1.4 Create a link for a feed.
  - Goal: from their own page, people give a feed to each friend in one form, and revoke one alone.
  - Scope: the form, the link to it below the list, the address of the feed on the page with a new link, and the README.
  - Checks: an HTTP test with two friends of whom one loses the feed; every combination of permissions; screenshots.

## 2. Exit

- [x] 2.1 Compare the feature with the specs, try real feed readers, and archive the change.
  - Scope: Miniflux and FreshRSS with a new article, an edited one, a limit, an expired link, and a shared entry; 200 requests at the same moment, with one link and with 200, beside a page of the same and of another collection.
  - Checks: `scripts/check.sh`.
  - Unverified, since everything ran on one machine: feed readers other than Miniflux and FreshRSS, and hosted ones.
