## ADDED Requirements

### Requirement: Constraints for one-time and limited grants
The schema SHALL reject an unknown state of a one-time grant, a negative number of additions, and a root with either of the two.
It MUST NOT be relied on for the upper limit of additions or for AddArticles beside them, which decoding validates.

#### Scenario: Limited root
- **WHEN** trusted SQL sets a number of additions for the root grant
- **THEN** the database rejects it
