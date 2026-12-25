# Spec delta: security-boundaries

## MODIFIED Requirements

### Requirement: Database copies and compromise
A copy of one database SHALL be treated as disclosing its articles, whose URLs, titles, and tags might contain secrets, and its grant metadata, but no reusable bearer secrets and no authority for other collections.
A writer of a database MUST be assumed able to add a grant of its own, so integrity is not promised against it, and SQLite’s constraints are no sandbox for a malicious file.

#### Scenario: A writable database copy
- **WHEN** an attacker can write one collection database
- **THEN** that collection’s integrity and authorization are considered lost
