## Purpose

Defines owner-only deletion of a whole collection through the web interface, what deletion stops, and what it does not erase.

## ADDED Requirements

### Requirement: Owner-only collection deletion
Deleting a whole collection SHALL require the collection's root bearer and an explicit POST request through the web interface.
This authority MUST NOT be delegable: no child link, even with every permission, can delete the collection.

#### Scenario: Owner deletes the collection
- **WHEN** the owner submits the deletion form with the root bearer
- **THEN** the collection is deleted and the response is a receipt that does not depend on the now-invalid owner URL

#### Scenario: Delegated holder with every permission
- **WHEN** a holder of a child link with all eight permissions requests deletion
- **THEN** the request is denied and the collection is unchanged

### Requirement: Deletion removes articles and grants together
Deletion SHALL remove every article and every grant of the collection in one transaction, with the write settings of the other protected operations, and keep its identity and schema version.
An intact collection that stores neither grants nor articles counts as deleted, and every other operation MUST keep one root grant.

#### Scenario: Interrupted deletion
- **WHEN** a deletion fails or is cancelled before its transaction commits
- **THEN** all articles and grants are still stored, and the owner URL still works

#### Scenario: Neighboring collection
- **WHEN** an owner deletes one collection
- **THEN** the files of other collections are unchanged

### Requirement: Deleted collections stop authorizing requests
Once deletion commits, every bearer for the collection, including the owner’s, MUST be denied like an unknown one.

#### Scenario: Request after deletion
- **WHEN** any link of a deleted collection is presented after deletion commits
- **THEN** the request is denied

### Requirement: Live databases are not unlinked
Deletion MUST NOT unlink a collection's database file while other requests may still hold it.

#### Scenario: Concurrent request during deletion
- **WHEN** another request holds the collection's database while the owner deletes the collection
- **THEN** that request's database file is not removed from under it

### Requirement: Deletion does not erase backups
Collection deletion SHALL NOT be described as erasing backups or copies.
File removal and backup retention MUST be explained separately from logical deletion, and restoring an old backup can restore the collection and its links.

#### Scenario: Deletion receipt
- **WHEN** the owner deletes a collection
- **THEN** the receipt and operator guidance make no claim that backups or copies were erased
