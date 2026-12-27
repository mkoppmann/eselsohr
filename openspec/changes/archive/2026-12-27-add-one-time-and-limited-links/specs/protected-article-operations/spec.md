## ADDED Requirements

### Requirement: Opening a link
The opening of a one-time link SHALL check the presented grant and replace its hash in one transaction, so that only one of several openings succeeds.
A repetition checks the grant of the new bearer instead, and changes nothing.
The opening MUST change no other grant and no other field than the hash and the state of the one-time link.

#### Scenario: Two openings at once
- **WHEN** two connections open the same link with different values
- **THEN** one of them succeeds, and the other waits for it and is then denied, or is busy if the first one takes longer than the wait

#### Scenario: Opening ordered after a revocation
- **WHEN** an opening waits while the revocation of the link or of an ancestor commits
- **THEN** it is denied, and neither the previous nor the new bearer works

### Requirement: Additions of a limited grant
An authorized addition by a grant without additions left SHALL store nothing and report this, before it looks at the quota or the URL.
Otherwise, an addition that is accepted MUST decrease the number in the same transaction, for a stored URL just as for a new one if the grant lacks ReadArticles, and no other result decreases it.
A preview reports the same, but decreases nothing.

#### Scenario: Full collection
- **WHEN** a grant with one addition left adds an article to a full collection
- **THEN** the collection is reported as full, and one addition is left

#### Scenario: Failed commit
- **WHEN** an addition of a grant with one addition left is rolled back
- **THEN** no article is stored, and one addition is left

## MODIFIED Requirements

### Requirement: Adding an article
Unless no addition is left, an authorized one SHALL store nothing in a full collection and report that it is full, before the URL is compared with the stored ones.
Below the quota, it inserts an unread article at revision zero with a random identifier, or changes no stored article if one has the same canonical URL.
Without ReadArticles, the result MUST NOT tell which of the two happened, and both write to the file, because a commit without a write is so fast that it reveals a stored URL.

#### Scenario: Add a stored URL without ReadArticles
- **WHEN** a grant with only AddArticles adds a new URL and then a stored one with another title
- **THEN** both results are the same, both additions have written to the file, and the stored article is unchanged

#### Scenario: Two additions for the last free place
- **WHEN** two connections add different URLs to a collection with one free place
- **THEN** one of them succeeds, and the other waits for it and then finds the collection full, or is busy if the first one takes longer than the wait
