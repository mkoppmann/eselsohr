## ADDED Requirements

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
