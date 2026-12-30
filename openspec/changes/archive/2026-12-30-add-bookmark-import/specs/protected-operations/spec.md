## MODIFIED Requirements

### Requirement: Reading articles
Reading an article SHALL return it with its revision, or nothing if the collection does not store it.
A list needs ReadArticles on the whole collection.
The number of articles that a read loads MUST be bounded, whatever the collection stores, except for an export, which loads all of them.
A malformed article fails every read that returns it, and no other.
Beyond its types and text encoding, a result is validated after the transaction has ended, so that this delays no other connection.

#### Scenario: One-article grant requests a list
- **WHEN** a grant with ReadArticles on one article requests a list
- **THEN** the operation is denied

#### Scenario: Malformed article outside the result
- **WHEN** a holder reads one article or a page while an article that the read doesn’t return is malformed
- **THEN** the read succeeds

## ADDED Requirements

### Requirement: Importing articles
An authorized import SHALL insert an article for each bookmark whose URL is neither stored nor that of an earlier bookmark, all in one transaction, and return those that it inserted.
If they are more than the free places of the quota, it MUST store nothing and return both numbers.
All values of the bookmarks are read and checked before the operation begins.

#### Scenario: Failure in the middle
- **WHEN** storage fails or the operation is cancelled after it has inserted some of the articles
- **THEN** the collection contains none of them

#### Scenario: Addition during an import
- **WHEN** another connection adds an article while an import waits for the write lock
- **THEN** the import counts this article and doesn’t store its URL again
