# Proposal

## Why

Eselsohr is meant for one large collection instead of several small ones, but it can only order this collection by read state and time.
Tags let its owner group articles by topic, and a search finds a known article without paging through the list.

This change has no number among the milestones.
Its tasks 1.1 and 2.2 change the schema of version 1, which is possible while nobody uses Eselsohr 2 yet.

## What Changes

- Give each article up to ten tags, which are edited in the form for its title.
- Show the tags of an article wherever its title is listed for a reader.
- Filter the lists of a collection by one tag, chosen from those in use.
- Search the titles and URLs of a collection for a text, without regard to upper and lower case, also beyond ASCII.
- Add a ninth permission, ChangeTags, to the grants and to the forms for links.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `article-model`: an article has tags, and an edit replaces them.
- `validated-values`: what a tag is, how several of them are written in one line, and that a searched text is a validated value too.
- `capability-grants`: the permission to change tags.
- `operation-policy`: what this permission allows.
- `collection-administration` and `collection-deletion`: the number of permissions, which their requirements no longer name.
- `link-sharing`: the permissions of a link for an own device, among them the one to change tags.
- `collection-storage`: how tags are stored, and the form of a title that the search compares.
- `protected-article-operations`: the edit of title and tags, and lists that are limited to a tag or a searched text.
- `application-store`: the same lists, the tags in use, and the described permissions, for application code.
- `article-management`: tags on the pages, the filter, and the search.
- `web-interface`: the filter and the searched text in addresses.
- `page-design`: tags and searched texts on small screens and for assistive technology.
- `security-boundaries`: tags as possible secrets in the copy of a database.

## Non-goals

- Links that share the articles with one tag. The scope of such a link would grow and shrink with every edit, and would need its own rules for delegation and revocation.
- Tags in the form that adds an article.
- Renaming or merging a tag in all articles at once, colors, hierarchies, and suggestions while typing, which would need JavaScript.
- Several tags in one filter.
- SQLite’s full-text search, which stays out of the build, and a search in the contents of the linked pages, which Eselsohr doesn’t store.

## Dependencies and approval gates

The tasks for the pages change the same modules as the review of `add-link-sharing-and-owner-lifecycle` and follow it.
The deltas for the addresses in `web-interface` are written with the task of the filter, after that change has been archived, because both modify the same requirements.
D3 applies: the edit and the list each have a sealed request of their own.
No decision is open.

## Impact

- `Eselsohr.Article` and `Eselsohr.Listing`, the SQLite adapter with its schema, the Store and its runtime, and the pages.
- Schema version 1 changes, so collections that were created before can’t be used anymore. Nothing is deployed yet, and there is no migration.
- No new dependency.
