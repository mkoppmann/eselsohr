## MODIFIED Requirements

### Requirement: Bounded fetch concurrency
At most eight fetches SHALL be in progress at once on the whole server, and a further one MUST fail at once instead of waiting.
Only a limit of additions restricts a single link, and until it is used up, simultaneous submissions can all fetch, so its holder can still take all places, and other articles without a title then get their URL as one.

#### Scenario: Many simultaneous add requests
- **WHEN** twenty holders add articles without a title at the same time
- **THEN** no more than eight fetches are in progress at any time, and each article whose fetch found no place gets its URL as its title
