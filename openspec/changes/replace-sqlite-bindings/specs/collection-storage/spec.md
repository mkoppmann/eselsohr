## REMOVED Requirements

### Requirement: Bundled SQLite engine
**Reason**: The copy came with a library whose last release is from January 2024.
**Migration**: Install the SQLite library of the system, at least version 3.44.

## ADDED Requirements

### Requirement: SQLite of the system
The application SHALL link the shared SQLite library of the system, so that updates of the system also fix its weaknesses.
On NixOS and in the container image, this is the one from the pinned nixpkgs.
With a version before 3.44, the server and every command MUST stop at the start and name the version that they need.
A connection knows no extension for virtual tables, such as full-text search, even if the library contains it.
The text of every SQL statement is fixed in the source, and values only reach SQLite as parameters.

#### Scenario: A table for full-text search
- **WHEN** a statement creates or reads a virtual table of the module `fts5`
- **THEN** it fails, because the connection doesn’t know this module

#### Scenario: An old library
- **WHEN** the system contains SQLite 3.40, and somebody starts the server
- **THEN** it stops before it opens a collection, with a message that names SQLite 3.44
