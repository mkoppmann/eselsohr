## MODIFIED Requirements

### Requirement: Stored identity and schema version
Opening SHALL require that the file stores the identity of the requested collection and the supported schema version.
It MUST NOT initialize, migrate, or otherwise change a file, except where SQLite itself undoes an interrupted transaction or moves a write-ahead log into it.

#### Scenario: A file belonging to another collection
- **WHEN** the file’s stored identity differs from the requested collection
- **THEN** opening fails, and nothing else in the file is used
