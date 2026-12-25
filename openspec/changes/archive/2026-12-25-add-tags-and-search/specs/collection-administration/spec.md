# Spec delta: collection-administration

## MODIFIED Requirements

### Requirement: Operator collection creation
An operator command SHALL create a new collection file in the configured `collections` directory, with its identity, the current schema, and one root grant, all committed in one transaction.
The root grant MUST have every permission, whole-collection scope, and no expiration.
The command MUST NOT create the data or collections directory.

#### Scenario: Create a collection
- **WHEN** the operator runs the collection creation command
- **THEN** a new collection file exists in the `collections` directory with its identity, schema version, and exactly one root grant with every permission and no expiration

#### Scenario: Missing collections directory
- **WHEN** the operator runs the command with a data directory that has no `collections` directory
- **THEN** the command fails and creates no directory or file
