## ADDED Requirements

### Requirement: Constraints for one-time and limited grants
The schema SHALL reject an unknown state of a one-time grant, a negative number of additions, and a root that is one-time or has a number of additions.
It MUST NOT be relied on for the upper limit of additions, or to reject a number for a grant without AddArticles, which decoding validates.

#### Scenario: Limited root
- **WHEN** trusted SQL sets a number of additions for the root grant
- **THEN** the database rejects it
