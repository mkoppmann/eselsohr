# application-store Specification

## Purpose
How application code uses one presented bearer to describe its grant, to read, add, edit, and delete articles, to issue, list, and revoke links, and to delete the collection, without access to database connections, SQL, the data directory, or a clock.

## Requirements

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

### Requirement: Collection opened per operation
Each Store operation SHALL open the collection, run in one transaction, and close the connection before it returns, so operations under one binding do not share a snapshot.

#### Scenario: Collection file replaced between operations
- **WHEN** the operator replaces a collection file between two operations under one binding
- **THEN** the second operation opens and checks the replacement file

### Requirement: Missing collections are denied
A bearer for a collection without a file SHALL be denied exactly like one with an unknown secret, and no file is created.
Its response time can differ, because no database is opened.
A file that exists but can’t be opened is a storage fault and not a denial.

#### Scenario: Bearer for a nonexistent collection
- **WHEN** application code reads through a binding whose bearer names a collection with no file
- **THEN** the read is denied and no file is created

#### Scenario: Unopenable collection file
- **WHEN** the bearer’s collection file exists but is a symbolic link
- **THEN** the operation returns a fault, not a denial

### Requirement: No raw storage authority in application code
Application code MUST NOT receive a database connection, SQL, the data directory, the clock, or a way to construct a binding.
Only the runtime and tests SHALL construct bindings.
Opening files, SQL, and access to the directory stay in the private storage component, whose transaction and authority helpers no other component can import.

#### Scenario: Inspect the application-facing interface
- **WHEN** an external consumer uses the exports of the application-facing Store interface
- **THEN** none of them gives access to a connection, SQL, the data directory, the clock, or the constructor of a binding

### Requirement: Trusted clock from the binding
Each Store operation SHALL take the time once from the binding’s clock, after its transaction begins.
The executable supplies the host clock, and tests supply their own.
A clock can hold up a write transaction, so only trusted code constructs a binding.

#### Scenario: Clock sampled inside the transaction
- **WHEN** a bound clock records whether a transaction is active each time it is sampled
- **THEN** every sample during an operation occurs inside that operation’s transaction

### Requirement: Separate read and write interfaces
Describing the bound grant, reading articles, writing articles, issuing links, listing links, revoking links, and deleting the collection SHALL be separate capabilities, which a function can use only if its caller passes them.
The first two are the read capabilities; listing links is not one of them, since most code that shows articles has no use for it.
Previewing an addition belongs to writing articles, although it changes nothing, because only code that adds articles needs it.
Code that receives only the read capabilities MUST NOT be able to call a write operation, to issue, list, or revoke links, or to delete the collection, whatever the bound bearer permits.
Type checking enforces this for cooperating code; the test suite checks that a read-only function compiles, but not that a writing one is rejected.

#### Scenario: Read-only composition
- **WHEN** an application function receives only the read capabilities
- **THEN** it compiles only if it uses no write operation, neither issues, lists, nor revokes links, and doesn’t delete the collection

### Requirement: Revision metadata alongside articles
Reads through the Store SHALL return each article together with its stored revision, kept outside the article value.
Edits of the title, the tags, or the read state accept an expected revision and return the stored article with its resulting revision, while additions and deletions take none.

#### Scenario: Read and edit with the returned revision
- **WHEN** application code reads an article and submits a title change with the returned revision
- **THEN** the change succeeds and returns the article with its revision incremented once

### Requirement: Expected failures as small result types
Every operation SHALL report a denial or a fault, and edits of the title, the tags, or the read state also a missing article, a conflict, an invalid revision, or an exhausted revision.
A fault says whether the collection is busy, corrupt, or unavailable, and no failure contains submitted or stored data.
A storage fault MUST NOT be reported as a denial, and an unexpected exception MUST NOT become a result.

#### Scenario: Corrupt stored row
- **WHEN** an authorized read selects a malformed stored row
- **THEN** the operation reports a corrupt collection

#### Scenario: Contention
- **WHEN** another connection holds the collection’s write lock for longer than a title change waits
- **THEN** the operation reports a busy collection

### Requirement: Cleanup on exceptions and cancellation
An operation that throws an unexpected exception or is cancelled SHALL close the connection before the exception propagates, and roll back its transaction unless it is already committed.
A cancelled change can therefore be stored, so its caller can’t tell whether it was applied.

#### Scenario: Cancellation during a write
- **WHEN** a title change is cancelled inside its write transaction
- **THEN** the article is unchanged, the write lock is released, and the cancellation propagates

### Requirement: No unrestricted IO in application logic
Application functions SHALL receive the Store capabilities and any other narrow capability they need as arguments, and MUST NOT perform unrestricted IO, which belongs to the adapters and the executable.
Tests run them through the production SQLite handler, with a test clock and a temporary directory.
These restrictions limit cooperating code, not a compromised process.

#### Scenario: Review application signatures
- **WHEN** the signatures of application functions are reviewed
- **THEN** each takes only the capabilities it uses and none permits arbitrary IO

### Requirement: Store capabilities end with their request
The Store capabilities of a presented bearer SHALL be usable only while the request that presented it is handled, and requests MUST NOT share them.
Type checking enforces this for cooperating code without unrestricted IO; the test suite does not run negative compilation tests.
The bridge to the web server has unrestricted IO, so there only review ensures it.
Holding a capability proves no current authority, because every operation authorizes the bearer again.

#### Scenario: Keep a capability after the request
- **WHEN** application code returns a Store capability from the handling of its request
- **THEN** it does not compile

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
- **THEN** it receives all of them for the grant, and all except Delegate, InspectLinks, and RevokeLinks for a link below it

#### Scenario: Describe a grant at the last depth
- **WHEN** application code describes a grant at depth four with every permission
- **THEN** it receives all of them except Delegate, InspectLinks, and RevokeLinks for the grant, and none for a link below it

#### Scenario: Describe a revoked grant
- **WHEN** application code describes a bound bearer whose ancestor has been revoked
- **THEN** it is denied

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

### Requirement: Pages of the bound collection
Listing the bound collection SHALL return one page of at most 50 of its unread or of all its articles, newest first and in a fixed order for articles of the same time.
The caller can limit both lists to the articles with a tag, to those that a search finds, or to both.
Beside this page, it returns the articles directly before and after it, the number of pages, and the numbers of unread and of all articles within these limits.
The number of all articles of the collection is returned too, whatever the limits are.
It also returns the most used tags of the whole collection, at most 200, but without malformed ones, which only fail the reads that return their articles.
A page number after the last page SHALL give the last one, and an empty list has one empty page.
The caller can name an article, whose page is then returned instead, from the first of these lists that contains it: the requested one, all articles within the limits, and all articles of the collection.
Instead, it can ask for the article with a URL, which is then returned beside the page, with the page that lists it among all articles of the collection.
Everything that one call returns MUST come from the same state of the collection.

#### Scenario: Every article once
- **WHEN** application code lists all pages of a list while nobody changes the collection
- **THEN** they contain each article of this list exactly once, in the order of the list

#### Scenario: Articles with a tag
- **WHEN** application code lists the unread articles with a tag
- **THEN** it receives those that are unread and have this tag, and both numbers count only articles with this tag, beside the number of all articles of the collection

#### Scenario: Page of an article that has been read
- **WHEN** application code lists the unread articles and names an article that has been read
- **THEN** it receives the page of all articles that contains this one

#### Scenario: Page of an article that lost its tag
- **WHEN** application code lists the articles with a tag and names an article without it
- **THEN** it receives the page of all articles of the collection that contains this one

#### Scenario: Named article is missing
- **WHEN** application code names an article or a URL that the collection does not store
- **THEN** it receives the requested page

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

### Requirement: Preview of an addition
The Store SHALL tell application code what an addition of a URL would return at this moment, without adding or changing anything.
This requires the same permission as the addition, and the result reveals no more than that of the addition.
It takes no title, and promises nothing about a later addition, which checks everything again and can also fail because it has to write.

#### Scenario: Preview before an addition
- **WHEN** application code previews an addition and then adds the same URL, while nobody changes the collection or its grants and the addition doesn’t end with a fault
- **THEN** both results are the same

#### Scenario: Add-only holder previews a stored URL
- **WHEN** application code previews the addition of a URL that the collection already stores through a bearer without ReadArticles
- **THEN** it receives the same result as for a new URL

#### Scenario: Holder who may not add
- **WHEN** application code previews an addition through a bearer without AddArticles on the whole collection
- **THEN** it is denied like the addition
