## MODIFIED Requirements

### Requirement: Environment variables as the one mechanism
Every command that opens collections SHALL read its configuration only from the environment variables `ESELSOHR_DATA_DIR`, `ESELSOHR_LISTEN`, `ESELSOHR_PUBLIC_ORIGIN`, and `ESELSOHR_COLLECTION_QUOTA`.
No configuration file, command-line option for one of these values, or log level setting exists.

#### Scenario: Configure the application
- **WHEN** an operator configures the data directory, listener, public origin, and collection quota
- **THEN** the server and all other commands read every value from the same variables
