## MODIFIED Requirements

### Requirement: Collection quota
The operator sets one quota for all collections, the number of articles that each can hold, and one that has reached it is full until it is below it again.
Unless the link is used up, a permitted and valid addition to a full collection MUST store and fetch nothing, and its response SHALL say that the collection is full, the same for a stored and a new URL.
Besides, the quota only limits imports, and it never deletes an article, even if the operator lowers it or restores a backup with more.

#### Scenario: Last free place
- **WHEN** two additions with different URLs compete for the last free place
- **THEN** the collection stores at most one of them

#### Scenario: Stored URL in a full collection
- **WHEN** a holder submits a stored and a new URL to a full collection
- **THEN** both responses are the same except for the submitted values, also for a holder with ReadArticles
