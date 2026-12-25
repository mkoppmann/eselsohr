# bearer-credentials Specification

## Purpose
The credential in each link, and the digest that is stored in place of its secret.

## Requirements

### Requirement: Canonical bearer format
A bearer SHALL have the form `v2.<collection-id>.<secret>` with the 16 bytes of the collection’s UUIDv4 and a secret of 32 bytes, both in canonical base64url without padding.
Every other text MUST be rejected with an error that does not contain it, and an oversized one before it is decoded.
Parsing can’t tell whether a secret has enough entropy.

#### Scenario: Reject a noncanonical encoding
- **WHEN** a bearer has padding, whitespace, an unsupported version, nonzero unused bits, or an identifier that is not a UUIDv4
- **THEN** parsing fails

### Requirement: Collection-bound digest
Of a bearer, storage SHALL keep only a SHA-256 digest over a fixed prefix, the collection identifier, and the secret, and this digest MUST NOT be usable as a link.
The public identifier of a grant is independent of its secret.

#### Scenario: The same secret in two collections
- **WHEN** the same secret is combined with two different collection identifiers
- **THEN** the digests differ

### Requirement: Bearer values stay explicit
A parsed bearer SHALL be opaque, without a text, generic, or SQL representation, so that only an explicit call renders it.

#### Scenario: Logging a bearer by accident
- **WHEN** code tries to show, read, or store a parsed bearer without the rendering function
- **THEN** compilation fails

### Requirement: Lookup is not authorization
Finding a grant by the digest of a bearer SHALL only prove that the current transaction sees this grant, which may have expired.
The operation that uses the grant MUST check its ancestors, its expiration, and whether it permits the operation.
An unknown digest is an absence, while duplicate matches and malformed rows are corruption.

#### Scenario: An expired grant
- **WHEN** lookup finds an expired grant
- **THEN** it returns the grant, and the protected operation denies access
