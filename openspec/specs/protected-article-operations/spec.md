# protected-article-operations Specification

## Purpose
The operations that authenticate a presented bearer, check its current authority, and apply exactly the checked request in one SQLite transaction, currently reading articles and changing a title.

## Requirements

### Requirement: Named protected operations
Reading articles and changing a title SHALL each run as a named operation in a transaction of its own, which authenticates the bearer, checks its authority, and executes the request.
Every call MUST load the authority again, and there is no generic framework for authorized actions.

#### Scenario: Repeated reads reload authority
- **WHEN** the same bearer reads twice and its grant is revoked between the calls
- **THEN** the second read is denied

### Requirement: Current authority inside the transaction
In its transaction, an operation SHALL check the collection’s identity and schema version, find the grant of the bearer, load its ancestors up to the only root, take the time once, and decide by the operation policy.
The number of rows that are loaded for this MUST be bounded, whatever is stored, and an operation on one article loads no other article.

#### Scenario: A delegated reader at maximum depth
- **WHEN** a grant at depth four with valid ancestors and ReadArticles reads within its scope
- **THEN** the read succeeds

#### Scenario: An expired ancestor
- **WHEN** the deadline of any ancestor is at or before the time of the operation
- **THEN** the operation is denied

### Requirement: Sealed requests
The authorization SHALL seal the exact inputs of an operation in a private request, which is the only source of target and values for its execution: the scope of a read, and the article, title, and expected revision of a title change.
A sealed request MUST only be executable in the transaction that checked it, and a read transaction can’t execute writes.
The storage component exposes neither the connection nor the context of a transaction, nor a way to run a single action outside it.
A seal is neither a reusable token nor a proof of single use.

#### Scenario: Execute exactly the checked request
- **WHEN** a title change is authorized for one article and title, and another request is checked in the same transaction
- **THEN** executing the first one still uses its own article, title, and expected revision

#### Scenario: Forge or move a request
- **WHEN** code outside the authorization constructs a sealed request or uses one from another transaction
- **THEN** it does not compile

### Requirement: Reading articles
A read SHALL return the articles of the requested scope with their revisions, in no defined order and without pagination.
A missing article or an empty collection gives an empty list, and one malformed article in the scope fails the whole read.

#### Scenario: Add-only access cannot read
- **WHEN** a grant holding only AddArticles requests a read
- **THEN** the read is denied

#### Scenario: Malformed article outside the scope
- **WHEN** a one-article grant reads its article while another article of the collection is malformed
- **THEN** the read succeeds

#### Scenario: Read a missing article
- **WHEN** an authorized one-article read names an article that does not exist
- **THEN** it returns an empty list

### Requirement: Changing a title
A title change SHALL look at the submitted revision and the article only after the authorization, so that a denied request learns nothing about either.
A submitted revision supplies no authority, and one that storage can’t represent is reported as invalid.

#### Scenario: Revision check after authorization
- **WHEN** a grant without ChangeTitles submits an out-of-range revision
- **THEN** the operation is denied instead of reporting the revision

#### Scenario: A missing article
- **WHEN** an authorized title change names an article that does not exist
- **THEN** it reports that the article was not found

### Requirement: Revision conflicts and increments
A title change SHALL report a conflict when the submitted revision differs from the stored one, even if the title would stay the same.
At the stored revision, an unchanged title writes nothing, and a changed one increments the revision once.
At the largest revision, an edit that changes the article MUST be rejected.

#### Scenario: A stale no-op
- **WHEN** a title change submits an older revision with the current title
- **THEN** it reports a conflict

#### Scenario: Retrying a completed change
- **WHEN** a request that already changed the article is repeated with its original revision
- **THEN** it reports a conflict and changes nothing

### Requirement: Durable writes
A write SHALL require SQLite’s DELETE journal mode, synchronize the database, the journal, and their directory, and overwrite deleted content, and it fails if one of these settings is not in effect.
It MUST NOT convert a database that uses another journal mode.
Durability after a power loss and secure erasure are not verified, and on macOS `fsync` does not make the drive flush its cache.

#### Scenario: A database with a write-ahead log
- **WHEN** a title change runs on a database in WAL mode
- **THEN** it fails without changing the journal mode or the article

### Requirement: Commit and rollback
An operation SHALL report success only after its commit, and a failure, an unexpected exception, or a cancellation rolls back everything it changed.
Exceptions and cancellation propagate after the rollback.

#### Scenario: Cancellation after an update
- **WHEN** a title change is cancelled after its update but before the commit
- **THEN** the title and revision are both rolled back

#### Scenario: The commit reports contention
- **WHEN** another connection reads the database for longer than the commit waits
- **THEN** the operation reports the collection as busy, and no change persists

### Requirement: Short waits for other connections
An operation that another connection blocks SHALL wait for a short, limited time when it starts and again when it commits, before it reports the collection as busy.
Its authorization MUST follow the wait for its start, so that it uses the grants, the time, and the articles after that wait.
A commit that waits keeps other writes and new reads out, so only the reads in progress delay it.
A grant that expires during this second wait still counts, because the time is taken once.
A wait MUST NOT occupy an operating system thread, and a cancellation ends it.

#### Scenario: A commit during a read
- **WHEN** a title change commits while another connection reads the database
- **THEN** it admits no new reads, waits for this one to end, and succeeds

#### Scenario: Expiry during the wait
- **WHEN** a grant expires while its title change waits for the write lock
- **THEN** the title change is denied

### Requirement: Error categories
Errors SHALL contain no submitted or stored values.
An unknown bearer, a missing ancestor, a rejected chain, and a refused operation are denials; malformed or duplicate rows and inconsistent roots are corruption; a database that stays blocked is busy; and every other storage failure is a fault.

#### Scenario: A duplicate article row
- **WHEN** storage returns two rows for one article identifier
- **THEN** the operation reports corruption

### Requirement: Ordering with revocation
Authorization and article access SHALL see the same database state.
An operation that is ordered before a revocation may finish, and one that is authorized after the revocation commits MUST fail.

#### Scenario: Revocation commits first
- **WHEN** the revocation of an ancestor commits before a title change acquires the write lock
- **THEN** the title change is denied

#### Scenario: Two competing edits
- **WHEN** two connections change the title of an article at the same revision
- **THEN** one of them succeeds, and the other waits for it and then conflicts, or is busy if the first one takes longer than the wait

### Requirement: Caller contract
The caller SHALL use the connection for nothing else during the operation, supply a trusted clock, and leave the code that opened the connection after a failure, which closes it.
It neither closes the connection itself nor keeps it afterward.
An operation rejects a connection with an active transaction and leaves that transaction unchanged.
The types do not enforce the rest of this contract.

#### Scenario: A caller-owned transaction
- **WHEN** an operation is called on a connection inside an active transaction
- **THEN** it fails, and the caller’s changes are neither committed nor rolled back
