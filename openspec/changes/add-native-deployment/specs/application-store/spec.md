## MODIFIED Requirements

### Requirement: Missing collections are denied
A bearer for a collection without a file SHALL be denied exactly like one with an unknown secret, and no file is created.
Its response time can differ, because no database is opened.
A file that exists but can’t be opened is a storage fault and not a denial.
If the collections directory was removed, replaced, or detached since the server started, every bearer for a collection without a file SHALL receive the same storage fault instead.

#### Scenario: Unopenable collection file
- **WHEN** the collection file of the bearer is a symbolic link
- **THEN** the operation returns a fault, not a denial

#### Scenario: Replaced directory
- **WHEN** another directory without collections takes the place of the collections directory while the server runs, and a holder opens a bearer URL
- **THEN** the operation returns a fault, the page shows an error, and an operator message names the fault but not the bearer
