# application-store Specification

## Purpose
How application code describes the grant of one presented bearer and reads, adds, edits, and deletes articles with it, without access to database connections, SQL, the data directory, or a clock.

## Requirements

### Requirement: Bindings for one presented bearer
Each Store binding SHALL hold one presented bearer, the collections directory, the trusted clock, and the random generator for article identifiers, and its operations MUST act only on the collection that the bearer names.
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
Describing the bound grant, reading articles, and writing articles SHALL be separate capabilities, which a function can use only if its caller passes them.
Code that receives only the read capabilities MUST NOT be able to call a write operation, whatever the bound bearer permits.
Type checking enforces this for cooperating code; the test suite checks that a read-only function compiles, but not that a writing one is rejected.

#### Scenario: Read-only composition
- **WHEN** an application function receives only the read capabilities
- **THEN** it compiles only if it uses no write operation

### Requirement: Revision metadata alongside articles
Reads through the Store SHALL return each article together with its stored revision, kept outside the article value.
Title and read-state edits accept an expected revision and return the stored article with its resulting revision, while additions and deletions take none.

#### Scenario: Read and edit with the returned revision
- **WHEN** application code reads an article and submits a title change with the returned revision
- **THEN** the change succeeds and returns the article with its revision incremented once

### Requirement: Expected failures as small result types
Every operation SHALL report a denial or a fault, and title and read-state edits also a missing article, a conflict, an invalid revision, or an exhausted revision.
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
A separate read-only grant interface SHALL describe the bound bearer’s own grant: its permissions, its scope, and its expiration, if any.
It MUST NOT reveal the grant’s petname, ancestors, or depth, or any other grant.
An unknown, expired, or revoked bearer and a bearer for a missing collection MUST all be denied in the same way.

#### Scenario: Describe a one-article grant
- **WHEN** application code describes a bound bearer whose grant has DeleteArticles on one article
- **THEN** it receives that permission, the article’s scope, and the grant’s expiration, and no petname or ancestor

#### Scenario: Describe a revoked grant
- **WHEN** application code describes a bound bearer whose ancestor has been revoked
- **THEN** it is denied

### Requirement: Results of additions and deletions
An addition SHALL tell whether the collection already stored the URL only if the bound grant has ReadArticles, and otherwise return the same result for a new and a stored URL.
A deletion that succeeds SHALL return the same result whether or not the article still existed.
Neither returns an article or a revision.

#### Scenario: Reader adds a stored URL
- **WHEN** application code adds a URL that the collection already stores through a bearer with ReadArticles
- **THEN** the result says that the URL was already stored

#### Scenario: Add-only holder adds a stored URL
- **WHEN** application code adds a URL that the collection already stores through a bearer without ReadArticles
- **THEN** it receives the same result as for a new URL

#### Scenario: Delete a missing article
- **WHEN** application code with DeleteArticles on the whole collection deletes an article that does not exist
- **THEN** it receives the same result as for an existing article

### Requirement: Pages of the bound collection
Listing the bound collection SHALL return one page of at most 50 of its unread or of all its articles, newest first and in a fixed order for articles of the same time.
Beside this page, it returns the articles directly before and after it, and the number of pages, of unread articles, and of all articles.
A page number after the last page SHALL give the last one, and an empty list has one empty page.
The caller can name an article, whose page is then returned instead, from the list of all articles if the requested one does not contain it.
Instead, it can ask for the article with a URL, which is then returned beside the page, with the page that lists it among all articles.
Everything that one call returns MUST come from the same state of the collection.

#### Scenario: Every article once
- **WHEN** application code lists all pages of a list while nobody changes the collection
- **THEN** they contain each article of this list exactly once, in the order of the list

#### Scenario: Page of an article that has been read
- **WHEN** application code lists the unread articles and names an article that has been read
- **THEN** it receives the page of all articles that contains this one

#### Scenario: Named article is missing
- **WHEN** application code names an article or a URL that the collection does not store
- **THEN** it receives the requested page
