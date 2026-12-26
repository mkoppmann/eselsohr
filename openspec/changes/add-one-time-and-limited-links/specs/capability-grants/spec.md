## ADDED Requirements

### Requirement: Unopened grants
A child grant MAY be one-time, and is then unopened until an operation opens it.
An unopened grant MUST NOT be the parent of another, and no operation SHALL make an opened grant unopened again.

#### Scenario: Child of an unopened grant
- **WHEN** a chain contains an unopened grant above another one
- **THEN** validation rejects it

### Requirement: Grants with limited additions
A child grant with AddArticles MAY have a number of additions that are left, which SHALL only ever decrease.
A child of a grant with such a number MUST NOT have AddArticles, whatever number it has itself.

#### Scenario: Pass on a limited permission
- **WHEN** a grant with Delegate and three additions left is supplied as the parent of a child with AddArticles and one addition
- **THEN** the child is rejected

## MODIFIED Requirements

### Requirement: Root and child grants
A root grant SHALL have no parent, the scope of the whole collection, every permission, no expiration, and depth zero, and is neither one-time nor limited in its additions.
Every other grant MUST name a parent and have an expiration and a depth from one to four.

#### Scenario: A narrowed root is invalid
- **WHEN** a grant without a parent lacks a permission, is unopened, or has an article scope, an expiration, a limit of additions, or a nonzero depth
- **THEN** validation rejects it
