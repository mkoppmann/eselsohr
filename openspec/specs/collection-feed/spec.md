# collection-feed Specification

## Purpose
How people follow a collection in a feed reader: which links have a feed, what it contains, how it ends, and how feed readers request it again.
The [web-interface spec](../web-interface/spec.md) defines how pages lead to it.

## Requirements

### Requirement: Links with a feed
Only a link that permits reading the whole collection, and nothing else, SHALL have a feed, at `/b/<bearer>/feed`.
Feed readers store this address, often on the server of somebody else, so it must not allow more.
Any other holder receives its own page there, which names no feed.

#### Scenario: Link that can do more
- **WHEN** a holder who can read and add articles gives a feed reader the address of its page, or the same address with `/feed`
- **THEN** the feed reader finds no feed

### Requirement: Content of the feed
The feed SHALL be an Atom document of the type `application/atom+xml` with the 50 newest articles, read or unread, of those that `tag` and `search` select.
Each entry contains the title as plain text, the URL, the tags, and the time at which the article was added, but not its read state.
Its identifier stays the same when the article is edited.

#### Scenario: Read before the next request
- **WHEN** an article is added and marked as read before a feed reader requests the feed again
- **THEN** the feed contains this article

#### Scenario: Characters that have a meaning in XML
- **WHEN** a title contains `<b>`, `&amp;`, and U+FFFF, which XML forbids
- **THEN** the feed is well-formed and contains this title, with U+FFFD instead of U+FFFF

### Requirement: No access through parts of the feed
Feed readers show parts of a feed to others, for example a shared entry with the website of its feed.
Apart from what the articles contain, the feed MUST NOT contain its own address, the secret of the link, or an identifier that Eselsohr uses for the collection or an article.
As its website, it names the start page of the server.

#### Scenario: Shared entry
- **WHEN** the user of a feed reader shares an entry together with the website and the identifiers of the feed
- **THEN** the recipient gets no access to the collection

### Requirement: End of the feed
The feed SHALL say when its link expires, and from seven days before contain an entry that announces it.
This entry MUST stay the same until then, but be another one for a link with another deadline.
Once the link has expired or is revoked, the address receives the invalid-link response.

#### Scenario: Link for seven days
- **WHEN** a feed reader requests the feed of a link that was created for seven days on two different days
- **THEN** both responses contain the same entry, which names the deadline

### Requirement: Repeated requests
A response with a feed SHALL identify its content with an `ETag`, which stays the same until the content changes, also without any articles.
If `If-None-Match` contains this value and the link is still valid, the response MUST be 304 without the content.

#### Scenario: Nothing new
- **WHEN** a feed reader sends the `ETag` of its last response a day later, and nothing has changed
- **THEN** it receives 304, the same `ETag`, and no body

#### Scenario: Revoked link
- **WHEN** a feed reader sends the `ETag` of its last response after the link was revoked
- **THEN** it receives the invalid-link response
