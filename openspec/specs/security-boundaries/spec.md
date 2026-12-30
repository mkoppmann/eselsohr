# security-boundaries Specification

## Purpose
The threat model of Eselsohr, what it trusts, and what its mechanisms can’t enforce.

## Requirements

### Requirement: Capabilities bind collection, scope, and validity
A holder SHALL act only on the collection and within the scope of its grant, with its permissions, and while the grant and all its ancestors are valid.
A collection identifier only locates a file and MUST NOT authorize anything.

#### Scenario: A collection identifier without a secret
- **WHEN** a request knows a collection identifier but presents no valid secret for it
- **THEN** it receives no access to that collection

### Requirement: Indirect authority is explicit
A grant SHALL have one set of permissions for use and for delegation, except that limited additions can’t be passed on, so whoever can issue links with a permission is described as having it.
Delegate MUST allow issuing only a subset of the holder’s own rights.

#### Scenario: Issuance without a right
- **WHEN** a grant with Delegate but without ChangeTitles requests a child with ChangeTitles
- **THEN** issuance is denied

### Requirement: Threats
The design SHALL protect article contents, bearer secrets, the relationships of grants, and the integrity and availability of each collection against malicious requests, stolen URLs, leaked logs and referrers, malformed databases and bookmark files, races, hostile websites whose titles are fetched, and server-side request forgery.

#### Scenario: A hostile website
- **WHEN** a website whose title is fetched redirects to a private address
- **THEN** the server does not connect to this address

### Requirement: Trust assumptions
Security claims SHALL assume a trustworthy operator, operating system, clock, collections directory with all its writers, and cryptography, and maintained versions of SQLite and TLS.
Titles of HTTPS pages also depend on the authorities whose certificates the server trusts.
A clock that is set back revives expired grants, and one that is set forward expires them early.

#### Scenario: A clock set back
- **WHEN** the host clock is set to a time before an expired grant’s deadline
- **THEN** that grant authorizes again until the clock passes its deadline

### Requirement: Types and effects are not a sandbox
Types, private constructors, private packages, and effects SHALL be described as limiting mistakes of cooperating code only.
An attacker who controls the process or the data directory MUST be assumed to control every collection, because separate files are no isolation.
Where a spec says that something does not compile, this follows from a review of the exports and instances, because no test shows that the compiler rejects it.

#### Scenario: A compromised process
- **WHEN** malicious code runs with the application’s process privileges
- **THEN** every accessible collection is treated as at risk

### Requirement: Stolen bearer URLs are authority
Whoever has a bearer URL SHALL have its authority until it expires or is revoked, or until a one-time link is opened, because no account distinguishes a thief from the intended holder.

#### Scenario: A copied link
- **WHEN** someone other than the intended holder presents a valid bearer URL
- **THEN** they receive the grant’s authority

### Requirement: Revocation and deletion limits are stated
Security claims SHALL NOT state that revocation retracts data already delivered, or that deleting a collection erases its backups.
Restoring a backup can restore revoked authority, one-time links that were opened, and used-up additions, since only the database itself records them.

#### Scenario: A URL copied before revocation
- **WHEN** a bearer URL was used to download articles before its grant was revoked
- **THEN** revocation stops later use but cannot recall the delivered data

### Requirement: Database copies and compromise
A copy of one database SHALL be treated as disclosing its articles, whose URLs, titles, and tags might contain secrets, and the metadata of its grants, but no usable bearer secrets and no authority for other collections.
Whoever can write to a database MUST be assumed able to add a grant of their own, and the constraints of SQLite are no protection against a malicious file.

#### Scenario: A writable database
- **WHEN** an attacker can write the database of a collection
- **THEN** that collection’s integrity and authorization are considered lost

### Requirement: Persisted authority is revalidated
Every protected operation SHALL load the grant and its ancestors, read the clock, check the policy, and act on the collection in one transaction, so an earlier check never justifies a later change.
Stored state MUST be validated even though it comes from SQLite, and malformed state grants no access.

#### Scenario: A malformed grant row
- **WHEN** the stored row of the presented grant or of an ancestor violates the rules for its fields
- **THEN** the protected operation reports corruption and grants no access
