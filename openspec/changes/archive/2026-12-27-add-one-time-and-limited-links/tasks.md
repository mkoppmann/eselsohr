# Tasks

One pull request each, in the order of the numbers.
Tasks 1.1 and 2.1 change the schema, so the stored backup of the tests has to be made again.

## 1. One-time links

- [x] 1.1 Let grants be unopened, and deny them everything.
  - Goal: the safe half comes first, so that no later task can forget the state.
  - Scope: the state in `Eselsohr.Capability`, the policy with an operation for the opening, the column, the codec, and the description of an unopened grant, which every page treats as an invalid link until 1.3.
  - Non-goals: opening and creating such links.
  - Checks: properties of the policy and of attenuation over generated trees with unopened grants; an SQLite test that runs every operation of the Store with an unopened grant that has all permissions.
- [x] 1.2 Open a one-time link in the Store.
  - Goal: exactly one opening succeeds, and only the secret and the state change.
  - Scope: a request for a one-time link, which no form offers yet; the derived secret, and the two capabilities of [design.md](design.md#repeated-submissions); [one deadline](design.md#one-deadline) for the link before and after the opening.
  - Checks: two connections for two openings, and for one beside a revocation or an expiration; every other column and grant unchanged; a used link that stays invalid whatever is opened later.
  - Execution: a second reviewer tries to get two working links, more rights, or a used link that works again.
- [x] 1.3 Add the page that opens a link.
  - Goal: a recipient gets the new address with one click, and neither a double click nor a preview costs it.
  - Scope: the page, the route `open`, the redirect with its notice, and the reason on the page for invalid links.
  - Checks: HTTP tests of the scenarios in the delta for `web-interface`, of the operator message of an opening that fails, and of all routes with an unopened link; in Chromium, a double click with a response after 400 ms, and a reload after a busy one; screenshots.
  - Execution: a second reviewer tries to open a link with GET and HEAD requests, or twice.
- [x] 1.4 List whether one-time links were opened.
  - Goal: a sender finds out that someone else was faster, and what to do then.
  - Scope: the state in the Store’s list, and its words on the page of created links.
  - Checks: SQLite and HTTP tests of unopened, opened, and usual links; an opened link that is revoked from an older list; screenshots.
- [x] 1.5 Offer one-time links.
  - Goal: holders can create them, so the feature is complete.
  - Scope: the choice in both forms and its field, the page of the new link, `docs/security-model.md`, the restore in `OPERATING.md`, and the README.
  - Checks: HTTP tests from the form to the opened link for a reader, a device, and one article; a restored backup from before the opening; screenshots, also in `docs/screenshots/`.

## 2. Limited additions

- [x] 2.1 Let grants have limited additions.
  - Goal: the rules are complete before an addition uses them.
  - Scope: the number in the grant, in its description, and in a request for a link, which no form offers yet; attenuation, and the permissions that a link can pass on; the column and the codec.
  - Checks: properties of attenuation and of the policy over generated trees with limited grants; a stored number that is negative, too large, at the owner’s grant, or without AddArticles.
- [x] 2.2 Count additions.
  - Goal: a link adds no more articles than it may, also at the same moment.
  - Scope: the decrease in the transaction of the addition, and the result for a used-up link, which the pages show like a full collection until 2.3.
  - Checks: a test for each row of the table in [design.md](design.md#what-counts); two connections with one addition left; a rollback; no fetch once none is left.
  - Security constraints: without ReadArticles, a stored and a new URL run the same statements.
  - Execution: a second reviewer tries to add more, and to find out whether a URL is stored.
- [x] 2.3 Show contributors what is left.
  - Goal: a contributor understands when the link is used up, also after a double click.
  - Scope: the number at the add form, and the page of a used-up link.
  - Checks: HTTP tests of the last addition, of a second and an invalid submission after it, and of the same response for a stored and a new URL; screenshots.
- [x] 2.4 Offer a limit.
  - Goal: a sender can ask for exactly one article.
  - Scope: the field in the form to share, the words on each page that describes a link, the number in the list, and the denial of useless links; the documents as in 1.5.
  - Checks: `LinkPageTests` for all permissions with and without a limit; HTTP tests of empty and malformed numbers, and of a link that could only pass on AddArticles; screenshots.

## 3. Exit

- [x] 3.1 Compare the feature with the specs, attack both parts together, and archive the change.
  - Scope: one-time links with limited additions, links below them, races over HTTP, a restored backup, and the documents read by someone who doesn’t know the feature.
  - Checks: `scripts/check.sh`, and the workflow `nix` for the documented commands.
  - Unverified, since everything ran on one machine:
    - months of real use, on real phones
    - the browsers inside of chat apps, their previews, and mail filters that open links
    - VoiceOver, TalkBack, and NVDA
    - a power loss while a link is opened
