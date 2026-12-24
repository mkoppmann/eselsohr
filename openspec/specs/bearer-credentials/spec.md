# bearer-credentials Specification

## Purpose
The credential carried in sharing links, and the digest that is stored in place of its secret.

## Requirements

### Requirement: Canonical bearer format
A bearer SHALL have the form `v2.<collection-id>.<secret>` with the 16 bytes of the collection’s UUIDv4 and a 32-byte secret, both in canonical unpadded base64url.
Every other text MUST be rejected, oversized input before it is decoded, with an error that does not contain it.
Parsing accepts every 32-byte secret, so it cannot establish that a secret has enough entropy.

#### Scenario: Round trip a bearer
- **WHEN** a canonical bearer is parsed and rendered
- **THEN** rendering returns the same text

#### Scenario: Reject a noncanonical encoding
- **WHEN** a bearer has padding, whitespace, an unsupported version, nonzero unused bits, or an identifier that is not a UUIDv4
- **THEN** parsing fails

### Requirement: Collection-bound digest
Of a bearer, storage SHALL keep only a SHA-256 digest over a fixed prefix, the collection identifier, and the secret.
A stored digest MUST NOT be usable as a sharing link, and the public identifier of a grant is independent of its secret, so a copy of one database reveals neither reusable secrets nor authority for other collections.

#### Scenario: The same secret in two collections
- **WHEN** the same secret is combined with two different collection identifiers
- **THEN** the digests differ

### Requirement: Bearer values stay explicit
A parsed bearer SHALL be opaque, without a text, generic, or SQL representation, so that only an explicit call renders it.

#### Scenario: Logging a bearer by accident
- **WHEN** code tries to show, read, or store a parsed bearer without the rendering function
- **THEN** compilation fails

### Requirement: Lookup is not authorization
Finding a grant by the digest of a bearer SHALL establish only that this grant is stored in the current transaction.
The protected operation that uses the grant MUST check its ancestry, its expiration, and the operation itself.
An unknown digest is an absence, while duplicate matches and malformed rows are corruption.

#### Scenario: An expired grant
- **WHEN** lookup finds an expired grant
- **THEN** it returns the grant, and the protected operation denies access

#### Scenario: A revoked grant
- **WHEN** a grant was revoked before a new transaction looks up its bearer
- **THEN** lookup finds nothing
