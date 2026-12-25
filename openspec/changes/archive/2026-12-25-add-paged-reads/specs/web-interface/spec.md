## MODIFIED Requirements

### Requirement: Storage faults
A denial from the Store SHALL produce the invalid-link response.
Contention SHALL produce 503 with `Retry-After: 1` and a page asking the holder to try again, and corrupt or unavailable storage SHALL produce 500 with the error page.
Corrupt or unavailable storage MUST produce an operator message that names the fault and the collection identifier and never contains the bearer.
Each operator message MUST be a line of its own, also when several requests fail at the same time.

#### Scenario: Busy collection
- **WHEN** another connection holds a collection exclusively for longer than the storage waits, while a holder opens its page
- **THEN** the response is 503 with `Retry-After: 1`, and no operator message is written

#### Scenario: Corrupt collection
- **WHEN** a holder opens a page that contains a corrupt article or is next to one
- **THEN** the response is 500 with the error page, and the operator message names the collection identifier but not the bearer

#### Scenario: Corrupt collections at the same time
- **WHEN** holders open the pages of several corrupt collections at the same time
- **THEN** each operator message is a complete line with the identifier of one of these collections
