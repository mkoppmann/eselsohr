## ADDED Requirements

### Requirement: Collection quota
The number of articles in a collection SHALL have a quota, which the operator sets for all collections, and a collection that has reached it is full.
A collection can exceed the quota after the operator lowers it or restores a backup, and counts as full until it is below the quota again.
The quota MUST NOT restrict any other operation than an addition or cause the deletion of an article.
An authorized addition of a valid URL and title to a full collection MUST store nothing and SHALL receive 409 with the holder’s page, a message that the collection is full, and the submitted values filled back into the form as escaped text.
The quota is checked in the transaction that inserts the article, after the authorization and before the comparison with stored URLs, so a stored URL receives the same response, also for a holder with ReadArticles.
A holder without ReadArticles can still learn how many places are free, which gives the number of articles if it knows the quota, and which URLs are stored, by filling the collection with additions that the owner sees, and again whenever a place becomes free.
The times of many additions can also tell it roughly how many articles there are, because each of them counts the articles.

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
- **WHEN** the operator lowers the quota below the number of articles in a collection
- **THEN** all its articles stay available, and additions are rejected until enough articles are deleted

## MODIFIED Requirements

### Requirement: Duplicate URLs
Adding a URL whose canonical rendering matches an article already in the collection SHALL store no second article and leave the existing article unchanged.
To a holder with ReadArticles, whose grant covers the whole collection because it may add, the response SHALL be 409 with its page, a message that the collection already contains the URL, and the submitted values filled back into the form as escaped text, unless the collection is full.
To a holder without ReadArticles, the response MUST NOT differ according to whether such an article exists, except that a nearly full disk can reject only a new URL, and that only a new URL takes one of the places that the quota leaves.

#### Scenario: Reader adds a stored URL
- **WHEN** a holder with ReadArticles and AddArticles submits a URL that the collection already contains, with a different title
- **THEN** the collection still contains one article with that URL and its old title, and the 409 response says so and shows the submitted title in the form

#### Scenario: Add-only holder submits a stored URL
- **WHEN** a holder with only AddArticles submits a URL that the collection already contains, with a different title
- **THEN** the receipt matches the receipt for a new article, and the stored article's title, read state, and revision are unchanged
