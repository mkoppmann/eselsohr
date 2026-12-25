## MODIFIED Requirements

### Requirement: Missing collections are denied
A bearer for a collection without a file SHALL be denied exactly like one with an unknown secret, and no file is created.
Its response time can differ, because no database is opened.
A file that exists but can’t be opened is a storage fault and not a denial.
If the collections directory itself was removed, replaced, or detached since the server started, no collection counts as missing, and a bearer for one without a file receives a storage fault too.
This fault MUST be the same for every identifier, so it reveals none.

#### Scenario: Bearer for a nonexistent collection
- **WHEN** application code reads through a binding whose bearer names a collection with no file
- **THEN** the read is denied and no file is created

#### Scenario: Unopenable collection file
- **WHEN** the bearer’s collection file exists but is a symbolic link
- **THEN** the operation returns a fault, not a denial

#### Scenario: Replaced directory
- **WHEN** another directory without collections takes the place of the collections directory while the server runs, and a holder opens a bearer URL
- **THEN** the operation returns a fault, the page shows an error, and an operator message names the fault but not the bearer
