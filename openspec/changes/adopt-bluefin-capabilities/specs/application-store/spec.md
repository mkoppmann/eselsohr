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
Each Store binding SHALL hold one presented bearer, the collections directory, the trusted clock, and the random generator for article identifiers, and its operations MUST act only on the collection the bearer names.
Application code selects all articles or one article identifier and never names a collection, so a binding cannot pair a bearer with another collection's file.
The bound bearer determines what each operation may do; using a Store operation grants no authority by itself.

#### Scenario: Two collections with repeated article IDs
- **WHEN** a binding for a bearer of collection A reads or changes the title of an article ID that also exists in collection B
- **THEN** the operation reads or changes only collection A

#### Scenario: Bound bearer lacks the permission
- **WHEN** application code changes a title through a binding whose bearer lacks ChangeTitles for that article
- **THEN** the operation returns EditDenied and nothing changes

### Requirement: Trusted clock from the binding
Each Store operation SHALL sample the binding's clock once inside its transaction, after the transaction begins.
The executable supplies the host clock, and tests supply fixed, advancing, or blocking clocks in the same way.
Whoever constructs a binding chooses its clock, which runs while a write transaction holds the collection's lock, so only trusted runtime and test code supplies it.

#### Scenario: Clock sampled inside the transaction
- **WHEN** a bound clock records whether a transaction is active each time it is sampled
- **THEN** every sample during an operation occurs inside that operation's transaction

### Requirement: Separate read and write interfaces
Describing the bound grant, reading articles, and writing articles SHALL be separate capabilities, which a function can use only if its caller passes them.
Code that receives only the read capabilities MUST NOT be able to call a write operation, whatever the bound bearer permits.
Type checking enforces this for cooperating code; the test suite checks a compiling positive control and does not run negative compilation tests.

#### Scenario: Read-only composition
- **WHEN** an application function receives only the read capabilities
- **THEN** it compiles only if it uses no write operation

### Requirement: No unrestricted IO in application logic
Application functions SHALL receive the Store capabilities and any other narrow capability they need as arguments, and MUST NOT perform unrestricted IO.
Unrestricted IO belongs to the adapters and the executable.
These interface restrictions limit cooperating code, not a compromised process.

#### Scenario: Review application signatures
- **WHEN** the signatures of application functions are reviewed
- **THEN** each takes only the capabilities it uses and none permits arbitrary IO
