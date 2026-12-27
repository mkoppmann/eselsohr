# collection-administration Specification

## Purpose
How an operator creates a collection and receives its owner URL.

## Requirements

### Requirement: Operator collection creation
Only an operator command SHALL create a collection, and the web interface MUST NOT offer a way to do so.
In one transaction, the command commits the identity, the current schema, and one root grant, which covers the whole collection, has every permission, and never expires.

#### Scenario: Create a collection
- **WHEN** the operator runs the command
- **THEN** a new file in the `collections` directory contains the identity, the schema version, and exactly this grant

### Requirement: Collection files are created exclusively
The command SHALL create the file with mode 0600, and only if nothing exists at its path.
It MUST NOT open, change, or replace an existing file, or create a directory, and a failure before the commit has succeeded leaves neither this file nor a journal behind.

#### Scenario: Existing file at the path
- **WHEN** a file already exists at the path of the new collection
- **THEN** creation fails, and the existing file is unchanged

### Requirement: Fresh owner secret
The 256 bits of the owner’s secret and the identifier of the collection SHALL come from the cryptographically secure random generator of the operating system.
No test of the format can establish this entropy.

#### Scenario: Two collections
- **WHEN** the operator creates two collections
- **THEN** their owner bearers have independently generated secrets

### Requirement: Owner URL shown once
The command SHALL print the owner URL, which consists of the public origin, `/b/`, and the bearer, once on standard output, with the identifier of the collection, and say that it grants full access and can’t be shown again.
Storage MUST keep only the hash of the secret, so no command or page can show this URL later.
If the output fails, the command SHALL fail and name the collection, but keep it, because a part of the output may have arrived.

#### Scenario: Owner URL shown at creation
- **WHEN** the operator creates a collection with the public origin `https://example.org`
- **THEN** the command prints the identifier of the collection and one URL that starts with `https://example.org/b/`

#### Scenario: Standard output on a full disk
- **WHEN** the operator redirects standard output to a file on a full disk
- **THEN** the command fails with a message that names the new collection
