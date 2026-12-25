## MODIFIED Requirements

### Requirement: Adding an article
An authorized addition to a collection with as many articles as the quota, or more, SHALL store nothing and report that the collection is full, before it compares the URL with the stored ones.
Any other authorized addition SHALL insert a new unread article at revision zero with a fresh random identifier, unless the collection already stores the canonical URL, in which case it changes no stored value.
The result tells a new and a stored URL apart only if the acting grant has ReadArticles, and the additions of both write to the collection file, because a commit without a write is so fast that it reveals a stored URL.
The operation fetches nothing.
Its sealed request holds the validated URL and title, while the quota comes from the caller like the clock.

#### Scenario: Add a new URL
- **WHEN** an authorized addition submits a URL the collection does not store
- **THEN** one unread article with that URL and title exists at revision zero after commit

#### Scenario: Add a stored URL
- **WHEN** an authorized addition submits a URL the collection already stores, with another title
- **THEN** the stored article’s title, read state, and revision are unchanged

#### Scenario: Result for an add-only grant
- **WHEN** a grant with only AddArticles adds a new URL and then a stored one
- **THEN** both results are the same, and both additions have written to the collection file

#### Scenario: Add without whole-collection scope
- **WHEN** a one-article grant holding AddArticles requests an addition
- **THEN** the operation is denied and inserts nothing

#### Scenario: Add to a full collection
- **WHEN** an authorized addition submits a new or a stored URL to a collection with as many articles as the quota
- **THEN** the operation reports that the collection is full and writes nothing

#### Scenario: Two additions for the last free place
- **WHEN** two connections add different URLs to a collection with one free place
- **THEN** one of them succeeds, and the other waits for it and then finds the collection full, or is busy if the first one takes longer than the wait
