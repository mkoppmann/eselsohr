## ADDED Requirements

### Requirement: Collection quota
The number of articles in a collection SHALL have a fixed quota, and a collection that has reached it is full.
It can exceed the quota through a restored backup or a lower quota in a later version, and counts as full until it is below it again.
An authorized addition of a valid URL and title to a full collection MUST store nothing and SHALL receive 409 with the holder’s page, a message that the collection is full, and the submitted values filled back into the form as escaped text.
The quota is checked in the transaction that inserts the article, after the authorization and before the comparison with stored URLs, so a stored URL receives the same response, also for a holder with ReadArticles.
A holder without ReadArticles can still learn how many places were free, and whether a URL is stored, by filling the collection with additions that the owner sees, and again after each later deletion.

#### Scenario: Last free place
- **WHEN** two additions with different URLs compete for the last free place of a collection
- **THEN** the collection stores at most one of them

#### Scenario: Stored URL in a full collection
- **WHEN** a holder with only AddArticles submits a stored and a new URL to a full collection
- **THEN** both responses are the same except for the submitted values, and nothing changes

#### Scenario: Holder without Add
- **WHEN** a holder without AddArticles submits an addition to a full collection
- **THEN** it receives the invalid-link response

#### Scenario: Space after a deletion
- **WHEN** an article of a full collection is deleted
- **THEN** the next authorized addition is stored

#### Scenario: More articles than the quota
- **WHEN** a holder adds an article to a collection that holds more articles than the quota
- **THEN** nothing is stored
