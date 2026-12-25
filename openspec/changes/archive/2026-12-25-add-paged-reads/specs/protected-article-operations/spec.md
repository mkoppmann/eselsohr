## MODIFIED Requirements

### Requirement: Named protected operations
Describing the presented grant, reading an article, listing a page of articles, adding an article, changing a title, changing the read state, and deleting an article SHALL each run as a named operation in a transaction of its own, which authenticates the bearer, checks its authority, and executes the request.
Every call MUST load the authority again, and there is no generic framework for authorized actions.

#### Scenario: Repeated reads reload authority
- **WHEN** the same bearer reads twice and its grant is revoked between the calls
- **THEN** the second read is denied

### Requirement: Reading articles
Reading an article SHALL return it with its revision, or nothing if the collection does not store it.
Listing articles SHALL require ReadArticles on the whole collection, and the number of articles that it loads and returns MUST be bounded, whatever the collection stores.
A malformed article fails every read that returns it, and no other.
Apart from their types and text encoding, the values of the loaded rows MUST be validated after the transaction has ended, so that this delays no other connection.

#### Scenario: Add-only access cannot read
- **WHEN** a grant holding only AddArticles requests an article or a list
- **THEN** the operation is denied

#### Scenario: One-article grant requests a list
- **WHEN** a grant with ReadArticles on one article requests a list
- **THEN** the operation is denied

#### Scenario: Malformed article outside the result
- **WHEN** a holder reads one article or a page while an article that the read doesn’t return is malformed
- **THEN** the read succeeds

#### Scenario: Read a missing article
- **WHEN** an authorized read names an article that does not exist
- **THEN** it returns nothing

#### Scenario: Malformed article in the result
- **WHEN** a read selects an article whose stored URL is invalid
- **THEN** it reports corruption after its transaction has ended
