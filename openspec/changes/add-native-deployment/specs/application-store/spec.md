## MODIFIED Requirements

### Requirement: Bindings for one presented bearer
A Store binding SHALL hold one presented bearer and what its operations need: the collections directory, the clock, the random generator, the quota of articles, and the order in which the operations on a collection take turns, which all bindings of a server share.
Its operations MUST act only on the collection that the bearer names, so application code never names a collection.
A binding proves no authority, because every operation authorizes the bearer again.

#### Scenario: Two collections with the same article
- **WHEN** a binding for a bearer of collection A changes an article whose identifier also exists in collection B
- **THEN** only the article in collection A changes

#### Scenario: Revocation or expiry between two calls
- **WHEN** an ancestor of the bound bearer is revoked, or its deadline passes, between two calls
- **THEN** the later call is denied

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
