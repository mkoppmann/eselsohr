# bearer-credentials Specification

## Purpose
The credential in each link, the digest that is stored in place of its secret, and how a one-time link, which the [link-sharing spec](../link-sharing/spec.md) defines, gets a new secret when it is opened.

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

### Requirement: Derived secret
The secret of an opened one-time link SHALL be derived with HMAC-SHA-256 from the previous secret, the collection identifier, a fixed prefix, and a value of 32 bytes that the holder submits.
The same value leads to the same secret again, and nobody can choose the secret, or guess it without knowing the previous one and the value.

#### Scenario: Repeated derivation
- **WHEN** the same bearer and value are combined twice, and then with another value
- **THEN** the first two secrets are equal, and the third one differs from them and from the previous secret

### Requirement: Value of an opening
The value that a page offers for an opening SHALL come from the same cryptographically secure generator as the bearers, but nothing shows whether a submitted one does.
Like them, it MUST NOT appear in a log, an exception, or an operator message, because it is all that someone who has the previous secret lacks.

#### Scenario: Opening that fails
- **WHEN** the storage reports a fault while a link is opened
- **THEN** the operator message contains neither the bearer nor the value
