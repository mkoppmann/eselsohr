# capability-grants Specification

## Purpose
Permissions, scopes, and grants, with the checks that keep a link from getting more rights, a wider scope, or a longer life than its parent.

## Requirements

### Requirement: Permission vocabulary
A grant SHALL hold any subset of nine permissions: ReadArticles, AddArticles, ChangeTitles, ChangeTags, ChangeReadState, DeleteArticles, Delegate, InspectLinks, and RevokeLinks.
No permission implies another.

#### Scenario: An add-only set excludes Read
- **WHEN** a set with only AddArticles is compared with one with only ReadArticles
- **THEN** neither includes the other

### Requirement: Collection-bound scopes
A scope SHALL be the whole collection, which includes each of its articles, or one article.
It means the collection that stores the grant, and an operation reaches no other, because it [checks the identity of the collection](../protected-operations/spec.md) that its bearer names.

#### Scenario: Repeated identifiers across collections
- **WHEN** two collections store a grant and an article with the same identifiers
- **THEN** a bearer of one collection reaches only its own article

### Requirement: Root and child grants
A root grant SHALL have no parent, the scope of the whole collection, every permission, no expiration, and depth zero, and is neither one-time nor limited in its additions.
Every other grant MUST name a parent and have an expiration and a depth from one to four.

#### Scenario: A narrowed root is invalid
- **WHEN** a grant without a parent lacks a permission, is unopened, or has an article scope, an expiration, a limit of additions, or a nonzero depth
- **THEN** validation rejects it

### Requirement: Attenuation
A child SHALL be accepted under a parent only if it names this parent, gains no permission, widens no scope, does not outlive the parent, and is exactly one level deeper.
The parent MUST hold Delegate and be at a depth below four, and neither may have expired.
At the very time of its expiration, a grant has already expired.

#### Scenario: Expiration at the check time
- **WHEN** a parent or child expires exactly at the supplied time
- **THEN** the child is rejected

#### Scenario: Grants at depth four cannot delegate
- **WHEN** a grant at depth four that holds Delegate is supplied as a parent
- **THEN** the child is rejected

### Requirement: Complete chains
Authority SHALL come only from a complete chain of one to five grants, from the requested one to the root, in which every child passes attenuation at the supplied time.
A chain is never sorted, truncated, or repaired, and a longer one MUST be rejected without examining the rest.

#### Scenario: A cycle
- **WHEN** a chain repeats a grant identifier, even with different contents
- **THEN** validation rejects it

#### Scenario: An expired or revoked ancestor
- **WHEN** an ancestor of the requested grant is expired, or missing because it was revoked
- **THEN** validation rejects the chain, even if this ancestor is not the parent

### Requirement: Limits of a validated chain
A validated chain SHALL only come from validation, and only proves that the supplied grants are consistent at the check time.
It MUST NOT be taken as proof that someone presented a bearer or that the grants are still stored.
Errors contain no submitted grants or identifiers.

#### Scenario: Consumers cannot forge a validated chain
- **WHEN** an external consumer tries to construct, coerce, update, or generically reconstruct a validated chain
- **THEN** compilation fails

### Requirement: Expired grants remain manageable
Link management SHALL validate the path to its target with the same checks, except that the grants on it may have expired.
This gives no validated chain, so it authorizes no other operation.

#### Scenario: An expired descendant
- **WHEN** link management receives a well-formed path to an expired descendant
- **THEN** it accepts the path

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
