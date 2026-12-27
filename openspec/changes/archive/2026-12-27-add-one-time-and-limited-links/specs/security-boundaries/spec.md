## MODIFIED Requirements

### Requirement: Revocation and deletion limits are stated
Security claims SHALL NOT state that revocation retracts data already delivered, or that deleting a collection erases its backups.
Restoring a backup can restore revoked authority, one-time links that were opened, and used-up additions, since only the database itself records them.

#### Scenario: A URL copied before revocation
- **WHEN** a bearer URL was used to download articles before its grant was revoked
- **THEN** revocation stops later use but cannot recall the delivered data

### Requirement: Stolen bearer URLs are authority
Whoever has a bearer URL SHALL have its authority until it expires or is revoked, or until a one-time link is opened, because no account distinguishes a thief from the intended holder.

#### Scenario: A copied link
- **WHEN** someone other than the intended holder presents a valid bearer URL
- **THEN** they receive the grant’s authority
