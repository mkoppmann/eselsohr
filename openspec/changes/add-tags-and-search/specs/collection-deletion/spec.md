# Spec delta: collection-deletion

## MODIFIED Requirements

### Requirement: Owner-only collection deletion
Deleting a whole collection SHALL require the collection's root bearer and an explicit POST request through the web interface.
This authority MUST NOT be delegable: no child link, even with every permission, can delete the collection.

#### Scenario: Owner deletes the collection
- **WHEN** the owner submits the deletion form with the root bearer
- **THEN** the collection is deleted and the response is a receipt that does not depend on the now-invalid owner URL

#### Scenario: Delegated holder with every permission
- **WHEN** a holder of a child link with every permission requests deletion
- **THEN** the request is denied and the collection is unchanged

### Requirement: Page that deletes the collection
The page of the owner SHALL link to a page with the deletion form, which says how many articles the collection contains, that they are deleted permanently, that every link to the collection stops working, and that backups can still contain it.
The server MUST require the confirmation in this form, because not every browser does.
Without it, a submission deletes nothing and receives 422 with the same page and a message at the confirmation, and a repeated or unknown one receives the response of an undecodable form.
Any other holder receives its own page at this address, which has no link to it.

#### Scenario: Missing confirmation
- **WHEN** the owner submits the form without the confirmation
- **THEN** the collection is unchanged, and the page says that nothing was deleted and why

#### Scenario: Holder with every permission
- **WHEN** a holder of a child link with every permission opens the address of the deletion form
- **THEN** it receives its own page, which has no link to this address

#### Scenario: Collection without a name
- **WHEN** an owner of several collections opens the deletion form of one
- **THEN** the number of its articles helps to recognize it
