## MODIFIED Requirements

### Requirement: Named protected operations
Describing the presented grant, reading an article, listing a page of articles, adding an article, changing a title, changing the read state, deleting an article, issuing a link, listing links, revoking a link, and deleting the collection SHALL each run as a named operation in a transaction of its own, which authenticates the bearer, checks its authority, and executes the request.
Every call MUST load the authority again, and there is no generic framework for authorized actions.

#### Scenario: Repeated reads reload authority
- **WHEN** the same bearer reads twice and its grant is revoked between the calls
- **THEN** the second read is denied

### Requirement: Adding an article
An authorized addition to a collection with as many articles as the quota, or more, SHALL store nothing and report that the collection is full, before it compares the URL with the stored ones.
Any other authorized addition SHALL insert a new unread article at revision zero with a fresh random identifier, unless the collection already stores the canonical URL, in which case it changes no stored value.
The result tells a new and a stored URL apart only if the acting grant has ReadArticles, and the additions of both write to the collection file, because a commit without a write is so fast that it reveals a stored URL.
The operation fetches nothing.
Its sealed request holds the validated URL and title, while the quota comes from the caller like the clock.

#### Scenario: Add a new URL
- **WHEN** an authorized addition submits a URL the collection does not store
- **THEN** one unread article with that URL and title exists at revision zero after commit

#### Scenario: Add a stored URL
- **WHEN** an authorized addition submits a URL the collection already stores, with another title
- **THEN** the stored article’s title, read state, and revision are unchanged

#### Scenario: Result for an add-only grant
- **WHEN** a grant with only AddArticles adds a new URL and then a stored one
- **THEN** both results are the same, and both additions have written to the collection file

#### Scenario: Add without whole-collection scope
- **WHEN** a one-article grant holding AddArticles requests an addition
- **THEN** the operation is denied and inserts nothing

#### Scenario: Add to a full collection
- **WHEN** an authorized addition submits a new or a stored URL to a collection with as many articles as the quota
- **THEN** the operation reports that the collection is full and writes nothing

#### Scenario: Two additions for the last free place
- **WHEN** two connections add different URLs to a collection with one free place
- **THEN** one of them succeeds, and the other waits for it and then finds the collection full, or is busy if the first one takes longer than the wait

### Requirement: Describing the presented grant
A grant description SHALL require only a valid chain for the presented bearer and return the permissions, scope, and expiration of its grant, the permissions that a link below it could have, and the time at which the chain was checked.
It leaves out the permissions about links where they have no effect, as the [application-store spec](../application-store/spec.md) defines.
It MUST NOT return the grant’s petname or depth, its ancestors, or any other grant.

#### Scenario: Describe an add-only grant
- **WHEN** a valid grant with only AddArticles requests its description
- **THEN** it receives AddArticles, whole-collection scope, and its expiration

#### Scenario: Describe an expired grant
- **WHEN** the deadline of the presented grant is at or before the time of the operation
- **THEN** the operation is denied

## ADDED Requirements

### Requirement: Listing links
A list of links SHALL require that the acting grant can inspect links, which is checked before any link is loaded.
It selects only links below the acting grant, and the operation policy MUST decide about each of them with its whole path, so that a mistake in the selection fails the list instead of revealing another grant.
It selects the title of an article only if the acting grant may read this article.
A malformed link, or one that exceeds its parent, fails every list that would contain it, and no other.
Apart from their types and text encoding, the loaded values are validated after the transaction has ended, so that this delays no other connection.

#### Scenario: Grant without InspectLinks
- **WHEN** a grant without InspectLinks lists links while a link below it is malformed
- **THEN** the operation is denied and doesn’t report corruption

#### Scenario: Expired links
- **WHEN** a link below the acting grant and the links below it have expired
- **THEN** the list contains all of them

#### Scenario: Link that exceeds its parent
- **WHEN** storage contains a link with a permission that its parent lacks
- **THEN** a list of the links above it reports corruption

### Requirement: Revoking a link
A revocation SHALL require that the acting grant can revoke links, which is checked before the selected link is looked up, and delete exactly the link of its sealed request together with everything below it.
The operation policy MUST decide about this link with the path to the root that the same transaction has loaded.
If this path is malformed, the operation reports corruption and changes nothing.
If the link doesn’t exist, the operation succeeds and changes nothing.
A holder with RevokeLinks can therefore tell a missing link from one that it may not revoke, but only if it already knows the random identifier.

#### Scenario: Revoke a link with links below it
- **WHEN** a grant with RevokeLinks revokes a link below it that has children of its own
- **THEN** the link and everything below it no longer exist after commit, and every other grant is unchanged

#### Scenario: Revoke a grant that is not below
- **WHEN** a grant revokes itself, one of its ancestors, or a sibling
- **THEN** the operation is denied and nothing changes

#### Scenario: Grant without RevokeLinks
- **WHEN** a grant without RevokeLinks revokes a link, whether it exists or not
- **THEN** the operation is denied

#### Scenario: Operation that waits for a revocation
- **WHEN** an edit, an issuance, a list, or a revocation with a link waits while a revocation of this link or of an ancestor commits
- **THEN** it is denied

#### Scenario: Link with a malformed path
- **WHEN** storage contains a link with a later deadline than its parent, and a grant above both revokes it
- **THEN** the operation reports corruption and changes nothing, while a revocation of the parent succeeds

#### Scenario: Cancelled revocation
- **WHEN** a revocation is cancelled after the deletion but before the commit
- **THEN** the link and everything below it still exist

### Requirement: Deleting the collection
The deletion of the collection SHALL require that the acting grant is the root, and delete every article, grant, and permission in its transaction, also malformed ones and those that refer to nothing.
The identity and the schema version stay, and the operation MUST NOT remove or replace the file.

#### Scenario: Link with every permission
- **WHEN** a grant below the root deletes the collection, whatever its permissions are
- **THEN** the operation is denied and nothing changes

#### Scenario: Operation that waits for the deletion
- **WHEN** an addition or any other operation with a link of the collection waits while the deletion commits
- **THEN** it is denied, and the collection stays without articles and grants

#### Scenario: Operation that began before the deletion
- **WHEN** an addition or any other operation began before the deletion
- **THEN** it finishes, and the deletion removes what it stored

#### Scenario: Cancelled deletion
- **WHEN** a deletion is cancelled while its commit waits for another connection
- **THEN** every article and every grant still exists
