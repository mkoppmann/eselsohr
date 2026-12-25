# Spec delta: capability-grants

## MODIFIED Requirements

### Requirement: Permission vocabulary
A grant SHALL hold any subset of nine permissions: ReadArticles, AddArticles, ChangeTitles, ChangeTags, ChangeReadState, DeleteArticles, Delegate, InspectLinks, and RevokeLinks.
No permission implies another.

#### Scenario: An add-only set excludes Read
- **WHEN** a set containing only AddArticles is compared with a set containing only ReadArticles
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
