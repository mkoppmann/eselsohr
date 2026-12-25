## MODIFIED Requirements

### Requirement: One-time owner URL
The creation command SHALL show the owner URL once on standard output, formed as the configured public origin, `/b/`, and the owner bearer, with the identifier of the collection and text saying that the URL grants full access and cannot be shown again.
Storage MUST keep only the secret's hash, and no later command or page can recover the URL.
If the URL can’t be written to standard output, the command SHALL fail and name the collection, but keep it, because a part of the output may have arrived.

#### Scenario: Owner URL shown at creation
- **WHEN** the operator creates a collection with the public origin `https://example.org`
- **THEN** the command prints the identifier of the collection and the owner URL, starting with `https://example.org/b/`, once

#### Scenario: Inspect stored data
- **WHEN** the new collection's database is inspected
- **THEN** it contains the bearer's hash and no reusable bearer secret

#### Scenario: Standard output on a full disk
- **WHEN** the operator redirects standard output to a file on a full disk
- **THEN** the command fails with a message that names the new collection
