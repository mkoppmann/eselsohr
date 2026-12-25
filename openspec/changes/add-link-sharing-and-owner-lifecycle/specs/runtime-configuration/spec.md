## ADDED Requirements

### Requirement: Collection quota format
`ESELSOHR_COLLECTION_QUOTA` SHALL set the quota of articles for every collection, as a positive whole number of any size in decimal digits, without a sign, leading zeros, or separators.

#### Scenario: Chosen quota
- **WHEN** the operator sets `ESELSOHR_COLLECTION_QUOTA` to `20000`
- **THEN** each collection accepts additions until it holds 20,000 articles

#### Scenario: Zero
- **WHEN** the operator sets `ESELSOHR_COLLECTION_QUOTA` to `0`
- **THEN** the command does not start, and its message names the variable

## MODIFIED Requirements

### Requirement: Environment variables as the one mechanism
The server and the collection creation command SHALL read their configuration only from the environment variables `ESELSOHR_DATA_DIR`, `ESELSOHR_LISTEN`, `ESELSOHR_PUBLIC_ORIGIN`, and `ESELSOHR_COLLECTION_QUOTA`.
No configuration file, command-line option, or log level setting exists.

#### Scenario: Configure the application
- **WHEN** an operator configures the data directory, listener, public origin, and collection quota
- **THEN** both commands read every value from the same variables

### Requirement: Required values and defaults
`ESELSOHR_DATA_DIR` and `ESELSOHR_PUBLIC_ORIGIN` SHALL be required.
`ESELSOHR_LISTEN` SHALL default to `127.0.0.1:6979` when unset, and `ESELSOHR_COLLECTION_QUOTA` to `5000`.

#### Scenario: Missing public origin
- **WHEN** a command starts without `ESELSOHR_PUBLIC_ORIGIN`
- **THEN** it does not start

#### Scenario: Default listener
- **WHEN** the server starts without `ESELSOHR_LISTEN`
- **THEN** it listens only on `127.0.0.1` port 6979

#### Scenario: Default quota
- **WHEN** the server starts without `ESELSOHR_COLLECTION_QUOTA`
- **THEN** each collection accepts additions until it holds 5,000 articles
