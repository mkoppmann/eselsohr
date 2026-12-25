# capability-grants Specification

## Purpose
Permissions, scopes, and grants, with the checks that keep delegated authority from growing in rights, target, depth, or lifetime.

## Requirements

### Requirement: Permission vocabulary
A grant SHALL hold any subset of nine permissions: ReadArticles, AddArticles, ChangeTitles, ChangeTags, ChangeReadState, DeleteArticles, Delegate, InspectLinks, and RevokeLinks.
No permission implies another.

#### Scenario: An add-only set excludes Read
- **WHEN** a set containing only AddArticles is compared with a set containing only ReadArticles
- **THEN** neither includes the other

### Requirement: Collection-bound scopes
A scope SHALL be either a whole collection or one article within a named collection.
A whole-collection scope includes every article of that collection, and scopes from different collections MUST never include each other.

#### Scenario: Repeated article identifiers across collections
- **WHEN** two one-article scopes name the same article identifier in different collections
- **THEN** neither includes the other

### Requirement: Root and child grants
A root grant SHALL have no parent, whole-collection scope, every permission, no expiration, and depth zero.
Every other grant is a child, which names another grant as its parent, has an expiration, and has a depth of one through four.

#### Scenario: A narrowed root is invalid
- **WHEN** a grant without a parent lacks a permission, or has an article scope, an expiration, or a nonzero depth
- **THEN** validation rejects it

#### Scenario: A child without a deadline is invalid
- **WHEN** a grant names a parent but has no expiration
- **THEN** validation rejects it

### Requirement: Attenuation
A child SHALL be accepted under a parent only if it names this parent, gains no permission, widens no scope, does not outlive the parent, and is exactly one level deeper.
The parent MUST hold Delegate and be at a depth below four, and neither may be expired.
A grant is valid only before its expiration, so it is expired at that very time.

#### Scenario: A child may share its parent’s deadline
- **WHEN** a child’s expiration equals its parent’s
- **THEN** the child is accepted if the other checks pass

#### Scenario: Expiration at the check time
- **WHEN** a parent or child expires exactly at the supplied time
- **THEN** the child is rejected

#### Scenario: Grants at depth four cannot delegate
- **WHEN** a grant at depth four that holds Delegate is supplied as a parent
- **THEN** the child is rejected

### Requirement: Complete chains
Authority SHALL come only from a complete chain of one to five grants from the requested grant to the root, in which every edge passes attenuation at the supplied time and every scope belongs to the expected collection.
A chain is never sorted, truncated, or repaired, and longer input is rejected without examining the rest.

#### Scenario: A missing intermediate parent
- **WHEN** a chain omits a grant between the requested grant and the root
- **THEN** validation rejects it

#### Scenario: A cycle
- **WHEN** a chain repeats a grant identifier, even with different contents
- **THEN** validation rejects it

#### Scenario: An expired or revoked ancestor
- **WHEN** an ancestor of the requested grant is expired, or missing because it was revoked
- **THEN** validation rejects the chain, although the edge between the requested grant and its parent may be valid

### Requirement: Limits of a validated chain
A validated chain SHALL only come from validation, and it proves that the supplied grants are consistent at the check time.
It MUST NOT be treated as proof that someone presented a bearer or that the grants are still stored, which every protected operation checks again in its own transaction.
Errors contain no submitted grants or identifiers.

#### Scenario: Consumers cannot forge a validated chain
- **WHEN** an external consumer tries to construct, coerce, update, or generically reconstruct a validated chain
- **THEN** compilation fails

### Requirement: Expired grants remain manageable
Link management SHALL validate the path to its target with the same checks, except that the grants on it may have expired.
The result is a list of grants and not a validated chain, so it authorizes no other operation.

#### Scenario: An expired descendant
- **WHEN** link management receives a well-formed path to an expired descendant
- **THEN** it accepts the path
