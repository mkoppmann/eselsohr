## ADDED Requirements

### Requirement: Opening a one-time link
Only an unopened grant SHALL be able to be opened, and only by itself, not by an ancestor.
Until then, every other operation except describing itself MUST be denied, whatever permissions it has.

#### Scenario: Read with an unopened grant
- **WHEN** an unopened grant with every permission requests any operation on articles, links, or the collection
- **THEN** the decision denies it

#### Scenario: Open twice
- **WHEN** a grant that is opened already, or was never one-time, requests to be opened
- **THEN** the decision denies it

### Requirement: Number of additions left
The number of additions left SHALL NOT change the decision about an addition, even if it is zero, so whoever stores the article has to check it.

#### Scenario: Grant that has none left
- **WHEN** a grant that can’t add any more articles requests to add one
- **THEN** the decision allows it, but the transaction that would store the article refuses it

## MODIFIED Requirements

### Requirement: Monotone policy
Removing permissions from a grant SHALL never enable an operation.
An ancestor MUST be allowed everything that its descendant is allowed, except opening this descendant and issuing a child below it.

#### Scenario: Ancestors dominate descendants
- **WHEN** a descendant in a generated grant tree is allowed an operation on articles, the collection, or links
- **THEN** each of its ancestors is allowed it too
