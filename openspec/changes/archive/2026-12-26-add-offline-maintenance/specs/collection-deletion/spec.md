## MODIFIED Requirements

### Requirement: Deletion does not erase backups
The receipt and the guidance for operators MUST NOT claim that a deletion erases backups or copies.
The guidance SHALL say that the file stays until a [cleanup](../collection-maintenance/spec.md), how long to keep backups, and that restoring an old one can restore the collection and its links.

#### Scenario: Deletion receipt
- **WHEN** the owner deletes a collection
- **THEN** the receipt says that backups can still contain it
