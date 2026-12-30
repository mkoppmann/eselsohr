# collection-deletion Specification

## Purpose
How the owner deletes a whole collection through the web interface, and what this doesn’t erase.

## Requirements

### Requirement: Owner-only collection deletion
Deleting a collection SHALL require its root bearer and an explicit POST request.
This authority MUST NOT be delegable.

#### Scenario: Owner deletes the collection
- **WHEN** the owner submits the deletion form
- **THEN** the collection is deleted, and the response redirects to a receipt whose address doesn’t contain the bearer

#### Scenario: Delegated holder with every permission
- **WHEN** a holder of a child link with every permission requests the deletion
- **THEN** it is denied, and the collection is unchanged

### Requirement: Page that deletes the collection
The page of the owner SHALL link to a page with the deletion form, which says how many articles are deleted permanently, because this helps to recognize the collection, that every link to the collection stops working, and that backups can still contain it.
Unless the collection is empty, it links to the export of its articles.
At this address, any other holder receives its own page, which has no link to the form.

#### Scenario: Collection without a name
- **WHEN** the owner of a collection with 12 articles opens the deletion form
- **THEN** the form says that the collection contains 12 articles

#### Scenario: Articles to keep
- **WHEN** the owner of a collection with articles opens the deletion form
- **THEN** the page offers the file with all of them

### Requirement: Confirmation of the deletion
The server MUST check the confirmation in the deletion form itself, because not every browser enforces it.
Without it, a submission of the owner SHALL delete nothing and receive 422 with the same page and a message at the confirmation, while any other holder is denied as always.
A repeated or unknown confirmation receives the response of an undecodable form.

#### Scenario: Missing confirmation
- **WHEN** the owner submits the form without the confirmation
- **THEN** the collection is unchanged, and the page says that nothing was deleted and why

### Requirement: Deletion removes articles and grants together
Deletion SHALL remove every article and every grant of the collection in one transaction, with the write settings of the other protected operations, and keep its identity and schema version.
An intact collection that stores neither grants nor articles counts as deleted, and every other operation MUST keep one root grant.

#### Scenario: Interrupted deletion
- **WHEN** a deletion fails or is cancelled before its transaction commits
- **THEN** all articles and grants are still stored, and the owner URL still works

### Requirement: Deleted collections stop authorizing requests
Once deletion commits, every bearer for the collection MUST be denied like an unknown one.
The invalid-link response names a deletion among the possible reasons, with the same text for everyone.

#### Scenario: Request after deletion
- **WHEN** any link of a deleted collection is presented
- **THEN** the request is denied

### Requirement: Live databases are not unlinked
Deletion MUST NOT unlink the database file, because other requests may still use it.

#### Scenario: Concurrent request during deletion
- **WHEN** another request has the database open while the owner deletes the collection
- **THEN** the file stays in place

### Requirement: Deletion does not erase backups
The receipt and the guidance for operators MUST NOT claim that a deletion erases backups or copies.
The guidance SHALL say that the file stays until a [cleanup](../collection-maintenance/spec.md), how long to keep backups, and that restoring an old one can restore the collection and its links.

#### Scenario: Deletion receipt
- **WHEN** the owner deletes a collection
- **THEN** the receipt says that backups can still contain it
