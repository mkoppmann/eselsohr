## ADDED Requirements

### Requirement: Store capabilities end with their request
The Store capabilities of a presented bearer SHALL be usable only while the request that presented it is handled, and requests MUST NOT share them.
Type checking prevents code without unrestricted IO from returning or storing a capability beyond this point; the test suite does not run negative compilation tests.
The bridge to the web server has unrestricted IO, so there only review ensures it.
Holding a capability proves no current authority, because every operation authorizes the bearer again.

#### Scenario: Keep a capability after the request
- **WHEN** application code returns a Store capability from the handling of its request
- **THEN** it does not compile

## MODIFIED Requirements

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

### Requirement: No unrestricted IO in application logic
Application functions SHALL receive the Store capabilities and any other narrow capability they need as arguments, and MUST NOT perform unrestricted IO, which belongs to the adapters and the executable.
Tests run them through the production SQLite handler, with a test clock and a temporary directory.
These restrictions limit cooperating code, not a compromised process.

#### Scenario: Review application signatures
- **WHEN** the signatures of application functions are reviewed
- **THEN** each takes only the capabilities it uses and none permits arbitrary IO
