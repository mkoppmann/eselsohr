## ADDED Requirements

### Requirement: One article per stored URL
The schema SHALL allow at most one article per stored URL, which is always the canonical rendering.

#### Scenario: A second article with the same URL
- **WHEN** trusted SQL inserts an article with the URL of an existing article
- **THEN** the database rejects it
