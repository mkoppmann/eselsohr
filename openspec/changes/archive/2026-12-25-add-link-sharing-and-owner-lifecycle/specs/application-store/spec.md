## MODIFIED Requirements

### Requirement: Bindings for one presented bearer
Each Store binding SHALL hold one presented bearer, the collections directory, the trusted clock, the random generator for identifiers and secrets, and the quota of articles, and its operations MUST act only on the collection that the bearer names.
Application code selects articles and never names a collection.
A binding proves no current authority, because every operation authorizes its bearer in a transaction of its own.

#### Scenario: Two collections with repeated article IDs
- **WHEN** a binding for a bearer of collection A reads or changes the title of an article ID that also exists in collection B
- **THEN** the operation reads or changes only collection A

#### Scenario: Bound bearer lacks the permission
- **WHEN** application code changes a title through a binding whose bearer lacks ChangeTitles for that article
- **THEN** the operation is denied and nothing changes

#### Scenario: Revocation or expiry between two calls
- **WHEN** an ancestor of the bound bearer is revoked, or its deadline passes, between two calls through one binding
- **THEN** the later call is denied

### Requirement: Separate read and write interfaces
Describing the bound grant, reading articles, writing articles, issuing links, listing links, revoking links, and deleting the collection SHALL be separate capabilities, which a function can use only if its caller passes them.
The first two are the read capabilities; listing links is not one of them, since most code that shows articles has no use for it.
Code that receives only the read capabilities MUST NOT be able to call a write operation, to issue, list, or revoke links, or to delete the collection, whatever the bound bearer permits.
Type checking enforces this for cooperating code; the test suite checks that a read-only function compiles, but not that a writing one is rejected.

#### Scenario: Read-only composition
- **WHEN** an application function receives only the read capabilities
- **THEN** it compiles only if it uses no write operation, neither issues, lists, nor revokes links, and doesn’t delete the collection

### Requirement: Results of additions and deletions
An addition SHALL tell every caller that may add whether the collection was full, and compare the URL with the stored ones only if it was not.
It SHALL tell whether the collection already stored the URL only if the bound grant has ReadArticles, and otherwise return the same result for a new and a stored URL.
A deletion that succeeds SHALL return the same result whether or not the article still existed.
Neither returns an article or a revision.

#### Scenario: Reader adds a stored URL
- **WHEN** application code adds a URL that the collection already stores through a bearer with ReadArticles
- **THEN** the result says that the URL was already stored

#### Scenario: Add-only holder adds a stored URL
- **WHEN** application code adds a URL that the collection already stores through a bearer without ReadArticles
- **THEN** it receives the same result as for a new URL

#### Scenario: Add to a full collection
- **WHEN** application code adds a new or a stored URL to a collection that has reached the quota of the binding
- **THEN** the result says that the collection is full, whether the bearer has ReadArticles or not

#### Scenario: Delete a missing article
- **WHEN** application code with DeleteArticles on the whole collection deletes an article that does not exist
- **THEN** it receives the same result as for an existing article

### Requirement: Own-grant description
A separate read-only grant interface SHALL describe the bound bearer’s own grant: its permissions, its scope, its expiration, if any, and the permissions that a link below it could have, which are none if the grant can’t issue links.
The result SHALL also contain the time of its transaction, since application code has no clock to tell how much time is left.
Both sets SHALL leave out Delegate, InspectLinks, and RevokeLinks where they have no effect, because the grant or the link below it lacks Delegate or is at depth four.
The description MUST NOT reveal the grant’s petname, its ancestors, or any other grant.
It tells a holder who can issue links whether its grant is at depth three, which the holder could also find out by issuing links below each other, and nobody else anything about the depth.
An unknown, expired, or revoked bearer and a bearer for a missing collection MUST all be denied in the same way.

#### Scenario: Describe a one-article grant
- **WHEN** application code describes a bound bearer whose grant has DeleteArticles on one article
- **THEN** it receives that permission, the article’s scope, the grant’s expiration, and the time of the transaction, and no petname or ancestor

#### Scenario: Describe a grant that can issue one more level
- **WHEN** application code describes a grant at depth three with every permission
- **THEN** it receives all of them for the grant, and the five article permissions for a link below it

#### Scenario: Describe a grant at the last depth
- **WHEN** application code describes a grant at depth four with every permission
- **THEN** it receives the five article permissions for the grant, and none for a link below it

#### Scenario: Describe a revoked grant
- **WHEN** application code describes a bound bearer whose ancestor has been revoked
- **THEN** it is denied

## ADDED Requirements

### Requirement: Results of issuing links
Issuing a link SHALL take its permissions, the whole collection or one article, its lifetime, and maybe a name from application code, and nothing else.
It returns the new bearer with the description of the link, which doesn’t contain the name, and the time from which its deadline was computed, or tells that the article is missing or that the limit of links is reached.
No other Store operation returns a bearer, and only this result contains the new one.

#### Scenario: Present an issued link
- **WHEN** application code issues a link to read one article and presents the returned bearer
- **THEN** it can read this article until the returned deadline, and every other operation except describing the grant is denied

#### Scenario: Time left of a new link
- **WHEN** application code issues a link for seven days, and its parent expires later
- **THEN** exactly seven days lie between the returned time and the returned deadline

#### Scenario: Issue a link through a read-only bearer
- **WHEN** application code issues a link through a bearer without Delegate
- **THEN** the operation is denied and nothing is stored

### Requirement: Results of listing links
Listing links SHALL return the links below the bound grant, including expired ones, as trees in which each link stands above those issued below it, and the time of its transaction.
Links with the same parent are ordered from the newest to the oldest.
Each entry has the identifier, the name, if any, the permissions, and the deadline of its link, and tells whether it reaches the whole collection or one article, whose title it contains only if the bound grant may read this article.
The permissions are those that the description of the link names to its holder.
The result MUST NOT contain a bearer, a hash, the identifier of an article, or anything about the bound grant, its ancestors, or its siblings.

#### Scenario: Delegated holder lists links
- **WHEN** application code lists links through the bearer of a link below which one other link was issued, while the owner has issued more
- **THEN** it receives only this one link, without the identifier or the name of the bound grant

#### Scenario: Titles for a holder without ReadArticles
- **WHEN** application code lists links through a bearer with InspectLinks but without ReadArticles, and one of them reaches one article
- **THEN** the entry says so without the title or the identifier of the article

### Requirement: Results of revoking links
Revoking a link SHALL take its identifier and nothing else, and return the same result for a link that was revoked and for one that no longer exists.
Revoking any other link is denied, including the bound one.

#### Scenario: Revoke a link twice
- **WHEN** application code revokes a link below the bound grant and repeats this
- **THEN** both calls succeed, and the bearers of this link and of the links below it are denied

#### Scenario: Revoke the bound link
- **WHEN** application code revokes the link of the bound bearer or the owner link
- **THEN** the operation is denied and nothing changes

### Requirement: Results of deleting the collection
Deleting the collection SHALL take no input besides the bound bearer, which has to be the owner’s, and return nothing.
Every later operation with any bearer of the collection is denied, including another deletion.

#### Scenario: Delete the collection twice
- **WHEN** application code deletes the collection through the owner’s bearer and repeats this
- **THEN** the first call succeeds, and the second one is denied

#### Scenario: Delete the collection through another bearer
- **WHEN** application code deletes the collection through the bearer of a link with every permission
- **THEN** the operation is denied and nothing changes
