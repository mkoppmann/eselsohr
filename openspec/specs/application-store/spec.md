# application-store Specification

## Purpose
The Store, through which application code uses the presented bearer of a request without access to a database connection, SQL, the data directory, or a clock.
The [protected-article-operations spec](../protected-article-operations/spec.md) defines what its operations check and change.
Opening a one-time link replaces its bearer, as the [link-sharing spec](../link-sharing/spec.md) says, and offering an opening means giving a page the value that this needs.

## Requirements

### Requirement: Bindings for one presented bearer
A Store binding SHALL hold one presented bearer, the collections directory, the clock, the random generator, the quota of articles, and the order in which operations on a collection take turns, which all bindings of a server share.
Its operations MUST act only on the collection that the bearer names, so application code never names one.
A binding proves no authority, because every operation on the collection authorizes the bearer again, or for a repeated opening the one that replaced it.

#### Scenario: Two collections with the same article
- **WHEN** a binding for a bearer of collection A changes an article whose identifier also exists in collection B
- **THEN** only the article in collection A changes

#### Scenario: Revocation or expiry between two calls
- **WHEN** an ancestor of the bound bearer is revoked, or its deadline passes, between two calls
- **THEN** the later call is denied

### Requirement: Collection opened per operation
Each operation SHALL open the collection, run in one transaction, and close the connection before it returns or passes on an exception, except the one that only gives a value for opening a one-time link.
So two operations can see different states of the collection, or another file.

#### Scenario: Collection file replaced between operations
- **WHEN** the operator replaces a collection file between two operations of one binding
- **THEN** the second operation opens and checks the new file

### Requirement: Missing collections are denied
A bearer for a collection without a file SHALL be denied exactly like one with an unknown secret, and no file is created.
Its response time can differ, because no database is opened.
A file that exists but can’t be opened is a storage fault and not a denial.
If the collections directory was removed, replaced, or detached since the server started, every bearer for a collection without a file SHALL receive the same storage fault instead.

#### Scenario: Unopenable collection file
- **WHEN** the collection file of the bearer is a symbolic link
- **THEN** the operation returns a fault, not a denial

#### Scenario: Replaced directory
- **WHEN** another directory without collections takes the place of the collections directory while the server runs, and a holder opens a bearer URL
- **THEN** the operation returns a fault, the page shows an error, and an operator message names the fault but not the bearer

### Requirement: No raw storage authority in application code
Application code MUST NOT receive a database connection, SQL, the data directory, the clock, or the constructor of a binding.
Only the runtime and tests SHALL construct one.
Opening files and SQL stay in a private component that application code can’t import.

#### Scenario: Inspect the application-facing interface
- **WHEN** someone reviews the exports of the Store interface
- **THEN** none of them gives access to a connection, SQL, the data directory, the clock, or the constructor of a binding

### Requirement: Trusted clock from the binding
Each operation SHALL take the time at most once from the clock of the binding, after its transaction has begun.
This clock can hold up a write transaction, so only trusted code may construct a binding.

#### Scenario: Clock sampled inside the transaction
- **WHEN** a clock records whether a transaction is active when it is asked
- **THEN** each successful operation except offering an opening asks it once, inside of its transaction

### Requirement: Separate read and write interfaces
Describing the bound grant, reading articles, writing them, issuing links, offering an opening, opening the bound link, listing links, revoking them, and deleting the collection SHALL be separate capabilities, and a function can use only those that its caller passes.
Code with only the first two MUST NOT be able to change anything or to list links, whatever the bearer permits.
Previewing an addition belongs to writing, which alone needs it.
The compiler enforces this for cooperating code.

#### Scenario: Read-only composition
- **WHEN** an application function receives only the capabilities to describe the grant and to read articles
- **THEN** it compiles only if it uses no other operation

### Requirement: Store capabilities end with their request
The capabilities of a presented bearer SHALL only be usable while its request is handled, and requests MUST NOT share them.
The compiler enforces this for cooperating code without unrestricted IO.
In the bridge to the web server, which has unrestricted IO, only review ensures it.

#### Scenario: Keep a capability after the request
- **WHEN** application code returns a Store capability from the handling of its request
- **THEN** it does not compile

### Requirement: Revision metadata alongside articles
Reads SHALL return each article with its stored revision, which is not a part of the article.
Edits take the revision that the caller expects, and return the stored article with its resulting revision.
Additions and deletions neither take a revision nor return one or an article.

#### Scenario: Read and edit with the returned revision
- **WHEN** application code reads an article and submits a title change with the returned revision
- **THEN** the change succeeds and returns the article with its revision incremented once

### Requirement: Expected failures as small result types
Every operation except offering an opening SHALL report a denial, or a fault that says whether the collection is busy, corrupt, or unavailable.
Edits also report a missing article, a conflict, and an invalid or exhausted revision.
A denial doesn’t tell its reason, and no failure contains submitted or stored data.
A fault MUST NOT be reported as a denial, and an unexpected exception MUST NOT become a result.

#### Scenario: Contention
- **WHEN** another connection holds the write lock of the collection for longer than a title change waits
- **THEN** the operation reports a busy collection

### Requirement: Own-grant description
The description of a usable grant SHALL contain its permissions, scope, expiration, and additions left, if any, the permissions that a link below it could have, and the time of the transaction.
It MUST leave out Delegate, InspectLinks, and RevokeLinks for a grant or link that can’t issue links itself, and every permission of a link below a grant that can’t.
It MUST NOT reveal the petname, the ancestors, or another grant.
Only a holder who can issue links learns whether its depth is three.

#### Scenario: Grant that can issue one more level
- **WHEN** application code describes a grant at depth three with every permission
- **THEN** it receives all of them for the grant, and all except Delegate, InspectLinks, and RevokeLinks for a link below it

### Requirement: Pages of the bound collection
Listing SHALL return a page of at most 50 articles, of the unread or of all, newest first and in a fixed order for the same time.
The caller can limit both lists to a tag, a searched text, or both.
Beside the page, it receives the articles directly before and after it, the number of pages, the sizes of both lists, the number of all articles in the collection, and its 200 most used tags, without malformed ones.
Everything that one call returns MUST come from the same state of the collection.

#### Scenario: Number after the last page
- **WHEN** application code asks for a page after the last one
- **THEN** it receives the last page, which is an empty one if the list is empty

### Requirement: Page of a certain article
The caller MAY name an article, and SHALL then get the page that contains it, from the first of these lists that does: the requested one, all articles within the limits, and all articles.
Instead, it can name a URL, and then receives the requested page and, if an article has this URL, this article and the number of its page among all articles.
If the named article isn’t stored, only the requested page is returned.

#### Scenario: Page of an article that lost its tag
- **WHEN** application code lists the articles with a tag and names an article without it
- **THEN** it receives the page of all articles that contains this one

### Requirement: Results of issuing links
Issuing a link SHALL take its permissions, the whole collection or one article, its lifetime, maybe a name and a limit of additions, and whether it is a one-time link, and nothing else.
It returns the new bearer, the description of the link, for a one-time link as it will be after the opening, but neither its name nor whether it is one-time, and the time from which its deadline was computed, or tells that the article is missing or that the limit of links is reached.

#### Scenario: Present an issued link
- **WHEN** application code issues a link to read one article for seven days and presents the returned bearer
- **THEN** it can only read this article and describe its grant, for exactly seven days after the returned time, if the parent expires later

### Requirement: Results of listing links
Listing links SHALL return the time and the links below the bound grant, also expired ones, as trees, siblings newest first.
An entry has the identifier, name, deadline, additions left, and the permissions the link describes once usable, and tells if a one-time link was opened and whether it reaches one article, with its title only if the bound grant may read it.
The result MUST NOT contain a bearer, a hash, an article’s identifier, or anything about the bound grant, its ancestors, or siblings.

#### Scenario: Link to an article that the holder can’t read
- **WHEN** application code lists links through a bearer without ReadArticles, and one of them reaches one article
- **THEN** the entry says so without the title or the identifier of the article

### Requirement: Values for opening links
One capability, which can’t open the link, SHALL give application code a new random value for each page that offers an opening, which is stored nowhere and has no text representation besides explicit rendering.
The value comes from the random generator alone, so it proves nothing about the bearer.

#### Scenario: Value for a denied bearer
- **WHEN** application code asks for a value through a bearer that is denied everything, and then opens the link with it
- **THEN** it receives a value, but the opening is denied

### Requirement: Results of opening a link
With another capability, opening the bound link with such a value SHALL return the new bearer or a failure.
Its other operation, which changes nothing, returns the same bearer if the link was opened with this value and is still valid, otherwise a denial, or a fault if the storage can’t tell.
Besides these and issuing a link, no operation returns a bearer.
After a fault of the opening, the link can be open nevertheless.

#### Scenario: Open and ask again
- **WHEN** application code opens an unopened link with a value and then asks for the result of this opening
- **THEN** both return the same bearer, which can do what the link permits, while the bound one is denied

#### Scenario: Another value
- **WHEN** application code asks for the result of an opening with another value than the one that opened the link
- **THEN** it receives a denial

### Requirement: Description of an unopened grant
The description of an unopened grant SHALL contain only its expiration and the time of the transaction, and be another kind of result than that of a usable grant, so that application code can’t confuse them.

#### Scenario: Unopened grant
- **WHEN** application code describes an unopened grant with every permission
- **THEN** the result contains neither permissions nor a scope
