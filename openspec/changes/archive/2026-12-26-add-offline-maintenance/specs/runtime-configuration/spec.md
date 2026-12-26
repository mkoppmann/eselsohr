## MODIFIED Requirements

### Requirement: Existing data directories
`ESELSOHR_DATA_DIR` SHALL name an existing directory that contains a directory `collections` for the files of the collections.
Its value is read as UTF-8, whatever the locale is, and a path in another encoding is rejected.
If one of the directories is missing or is a file, the command MUST fail without creating or changing anything in its place.

#### Scenario: Missing collections directory
- **WHEN** the data directory contains no `collections` directory
- **THEN** the command fails and creates no directory

#### Scenario: Name with an umlaut
- **WHEN** the name of the data directory contains an umlaut and the environment sets no locale
- **THEN** the commands use this directory
