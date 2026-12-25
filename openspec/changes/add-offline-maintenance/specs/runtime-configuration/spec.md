## MODIFIED Requirements

### Requirement: Environment variables as the one mechanism
Every command that opens collections SHALL read its configuration only from the environment variables `ESELSOHR_DATA_DIR`, `ESELSOHR_LISTEN`, `ESELSOHR_PUBLIC_ORIGIN`, and `ESELSOHR_COLLECTION_QUOTA`.
No configuration file, command-line option for one of these values, or log level setting exists.

#### Scenario: Configure the application
- **WHEN** an operator configures the data directory, listener, public origin, and collection quota
- **THEN** the server and all other commands read every value from the same variables

### Requirement: Existing data directories
`ESELSOHR_DATA_DIR` SHALL name an existing directory that contains an existing `collections` directory, where collection files are stored.
Its value is read as UTF-8, whatever the locale is, and a path in another encoding is rejected.
The commands MUST NOT create either directory, and a path naming a file instead of a directory MUST be rejected without rewriting it.

#### Scenario: Data directory
- **WHEN** the configured data directory does not exist or names a regular file
- **THEN** the command does not start

#### Scenario: Missing collections directory
- **WHEN** the configured data directory exists but contains no `collections` directory
- **THEN** the command does not start and creates no directory

#### Scenario: Name with an umlaut
- **WHEN** the name of the data directory contains an umlaut and the environment sets no locale
- **THEN** the commands use this directory
