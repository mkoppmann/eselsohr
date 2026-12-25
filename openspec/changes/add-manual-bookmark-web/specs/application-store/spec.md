## ADDED Requirements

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

## MODIFIED Requirements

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
- **WHEN** an authorized read encounters a malformed stored row
- **THEN** the operation reports a corrupt collection

#### Scenario: Contention
- **WHEN** another connection holds the collection’s write lock for longer than a title change waits
- **THEN** the operation reports a busy collection
