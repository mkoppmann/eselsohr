## ADDED Requirements

### Requirement: Describing the presented grant
A grant description SHALL require only a valid chain for the presented bearer and return the permissions, scope, and expiration of its grant.
It MUST NOT return the grant’s petname or depth, its ancestors, or any other grant.

#### Scenario: Describe an add-only grant
- **WHEN** a valid grant with only AddArticles requests its description
- **THEN** it receives AddArticles, whole-collection scope, and its expiration

#### Scenario: Describe an expired grant
- **WHEN** the deadline of the presented grant is at or before the time of the operation
- **THEN** the operation is denied

### Requirement: Adding an article
An addition SHALL insert a new unread article at revision zero with a fresh random identifier, unless the collection already stores the canonical URL, in which case it changes no stored value.
The result tells these outcomes apart only if the acting grant has ReadArticles, and both write to the collection file, because a commit without a write is so fast that it reveals a stored URL.
The operation fetches nothing.
Its sealed request holds the validated URL and title.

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

### Requirement: Changing the read state
A read-state change SHALL follow the rules of a title change with ReadArticles and ChangeReadState, and its sealed request holds the article, the state, and the expected revision.

#### Scenario: Read-state change without Read
- **WHEN** a grant with ChangeReadState but without ReadArticles requests a read-state change
- **THEN** the operation is denied and the article is unchanged

#### Scenario: Mark read at the current revision
- **WHEN** an authorized read-state change marks an unread article read with its current revision
- **THEN** the article is read and its revision is incremented once

### Requirement: Deleting an article
A deletion SHALL remove the article of its sealed request, together with the grants scoped to it and their descendants.
It takes no revision, and a deletion that succeeds returns the same result whether or not the article existed.

#### Scenario: Delete without Read
- **WHEN** a grant holding only DeleteArticles on an article deletes it
- **THEN** the article and the grants scoped to it, including the presented grant, no longer exist after commit

#### Scenario: Delete a missing article
- **WHEN** a whole-collection grant holding DeleteArticles deletes an article that does not exist
- **THEN** the operation returns the same result as a deletion that removed an article

## MODIFIED Requirements

### Requirement: Named protected operations
Describing the presented grant, reading articles, adding an article, changing a title, changing the read state, and deleting an article SHALL each run as a named operation in a transaction of its own, which authenticates the bearer, checks its authority, and executes the request.
Every call MUST load the authority again, and there is no generic framework for authorized actions.

#### Scenario: Repeated reads reload authority
- **WHEN** the same bearer reads twice and its grant is revoked between the calls
- **THEN** the second read is denied

### Requirement: Sealed requests
The authorization SHALL seal the exact inputs of an operation in a private request, which is the only source of target and values for its execution, such as the scope of a read, or the article, title, and expected revision of a title change.
A sealed request MUST only be executable in the transaction that checked it, and a read transaction can’t execute writes.
The storage component exposes neither the connection nor the context of a transaction, nor a way to run a single action outside it.
A seal is neither a reusable token nor a proof of single use.

#### Scenario: Execute exactly the checked request
- **WHEN** a title change is authorized for one article and title, and another request is checked in the same transaction
- **THEN** executing the first one still uses its own article, title, and expected revision

#### Scenario: Forge or move a request
- **WHEN** code outside the authorization constructs a sealed request or uses one from another transaction
- **THEN** it does not compile

### Requirement: Revision conflicts and increments
A title or read-state change SHALL report a conflict when the submitted revision differs from the stored one, even if the article would stay the same.
At the stored revision, an edit that changes nothing writes nothing, and any other increments the revision once.
At the largest revision, an edit that changes the article MUST be rejected.

#### Scenario: A stale no-op
- **WHEN** a title change submits an older revision with the current title
- **THEN** it reports a conflict

#### Scenario: Retrying a completed change
- **WHEN** a request that already changed the article is repeated with its original revision
- **THEN** it reports a conflict and changes nothing

#### Scenario: A stale read-state change
- **WHEN** a read-state change submits an older revision with the current read state
- **THEN** it reports a conflict

### Requirement: Commit and rollback
An operation SHALL report success only after its commit, and a failure, an unexpected exception, or a cancellation rolls back everything it changed.
Exceptions and cancellation propagate after the rollback.

#### Scenario: Cancellation after an update
- **WHEN** a title change is cancelled after its update but before the commit
- **THEN** the title and revision are both rolled back

#### Scenario: The commit reports contention
- **WHEN** another connection reads the database for longer than the commit waits
- **THEN** the operation reports the collection as busy, and no change persists

#### Scenario: Cancellation after a deletion
- **WHEN** a deletion is cancelled after it removed the article but before the commit
- **THEN** the article and the grants scoped to it still exist
