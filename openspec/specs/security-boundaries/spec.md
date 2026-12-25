# security-boundaries Specification

## Purpose
The threat model, the trust assumptions, and the limits of enforcement that bound every security claim of Eselsohr 2.

## Requirements

### Requirement: Capabilities bind collection, scope, and validity
A holder SHALL act only on its grant’s collection and scope, with its permissions, and while the grant and all its ancestors are valid.
A collection identifier merely locates a file and MUST NOT authorize access, which takes a valid bearer secret.

#### Scenario: A collection identifier without a secret
- **WHEN** a request knows a collection identifier but presents no valid bearer secret for it
- **THEN** it receives no access to that collection

### Requirement: Indirect authority is explicit
Use and delegation rights SHALL share one permission set, so a holder who can issue a link with a permission is described as having that permission.
Delegate MUST allow issuing only a subset of the parent’s rights, and it controls newly issued authority, not copies of the parent’s own bearer URL.

#### Scenario: Issuance without a right
- **WHEN** a grant with Delegate but without ChangeTitles requests a child holding ChangeTitles
- **THEN** issuance is rejected

### Requirement: Threats and trust assumptions
The design SHALL protect article contents, bearer secrets, grant relationships, and each collection’s integrity and availability against malicious requests, stolen URLs, leaked logs and referrers, malformed databases, hostile websites whose titles are fetched, races, and server-side request forgery.
It trusts the operator, the operating system, the host clock, the collections directory and its writers, the cryptographic implementation, and an adequately maintained SQLite and TLS stack, and for the titles of HTTPS pages also the authorities whose certificates the server trusts.
Setting the clock back revives expired grants, and setting it forward expires them early.

#### Scenario: A clock set back
- **WHEN** the host clock is set to a time before an expired grant’s deadline
- **THEN** that grant authorizes again until the clock passes its deadline

### Requirement: Types and effects are not a sandbox
Types, private constructors, private packages, and effects SHALL be described as limiting mistakes of cooperating code only.
Where a spec says that something does not compile, this follows from a review of the exports and instances, because no negative compilation tests run.
An attacker who controls the process or the data directory MUST be assumed to control every collection, because separate files are not isolation.

#### Scenario: A compromised process
- **WHEN** malicious code runs with the application’s process privileges
- **THEN** every accessible collection is treated as at risk

### Requirement: Stolen bearer URLs are authority
Possession of a bearer URL SHALL be treated as authority until its expiration or revocation, because no account distinguishes a thief from the intended holder.

#### Scenario: A copied link
- **WHEN** someone other than the intended holder presents a valid bearer URL
- **THEN** they receive the grant’s authority

### Requirement: Revocation and deletion limits are stated
Security claims SHALL NOT state that revocation retracts data already delivered, or that deleting a collection erases its backups.
Restoring a backup can restore revoked authority, since preventing this needs external trusted state that the design does not have.

#### Scenario: A URL copied before revocation
- **WHEN** a bearer URL was used to download articles before its grant was revoked
- **THEN** revocation stops later use but cannot recall the delivered data

### Requirement: Database copies and compromise
A copy of one database SHALL be treated as disclosing its articles, whose URLs, titles, and tags might contain secrets, and its grant metadata, but no reusable bearer secrets and no authority for other collections.
A writer of a database MUST be assumed able to add a grant of its own, so integrity is not promised against it, and SQLite’s constraints are no sandbox for a malicious file.

#### Scenario: A writable database copy
- **WHEN** an attacker can write one collection database
- **THEN** that collection’s integrity and authorization are considered lost

### Requirement: Persisted authority is revalidated
Every protected operation SHALL load the grant and its ancestors, read the clock, check the policy, and act on the collection in one transaction, so no earlier check can justify a later change.
Stored state MUST be validated instead of trusted because it came from SQLite, and malformed state grants no access.

#### Scenario: A check before revocation
- **WHEN** a grant was checked in an earlier transaction and has since been revoked
- **THEN** a new protected operation denies access

#### Scenario: A malformed grant row
- **WHEN** a stored grant row violates its field requirements
- **THEN** the protected operation reports corruption and grants no access
