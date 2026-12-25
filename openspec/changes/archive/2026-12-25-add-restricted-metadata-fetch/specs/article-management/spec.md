## ADDED Requirements

### Requirement: Addition without a title
If Eselsohr can fetch titles, a holder with AddArticles on the whole collection SHALL be able to add an article without a title.
A title that is empty or consists only of whitespace and invisible characters counts as none, unless it has more than 4,096 code points.
The article SHALL get the title of the page behind its URL as the [public-web-fetch spec](../public-web-fetch/spec.md) defines it, or the host of the URL if there is none.
The add form MUST say this next to the field for the title, and that it can take a few seconds.
For a holder without ReadArticles, the response MUST be the same whichever of both became the title, although its time depends on the website and can hint at it.
If Eselsohr can’t fetch titles, the form requires one.

#### Scenario: Page with a title
- **WHEN** a holder submits the URL of a page without entering a title
- **THEN** the collection contains a new article with the title of the page, and the response is the one for an addition with a title

#### Scenario: Page without a title
- **WHEN** a holder submits `https://example.org/notes` without a title, and no title is found
- **THEN** the collection contains a new article with the title `example.org`, and the response is the same as for a page with a title

#### Scenario: Invalid URL without a title
- **WHEN** a holder submits an invalid URL without a title
- **THEN** the 422 response names only the field for the URL, and nothing is fetched

#### Scenario: Title that breaks a rule
- **WHEN** a holder submits a title of 501 letters or one with a control character
- **THEN** the 422 response names the field for the title, and nothing is fetched

#### Scenario: Stored URL without a title
- **WHEN** a holder with ReadArticles submits a stored URL without a title, and the collection has a free place
- **THEN** the response is the one for a stored URL with a title, and nothing is fetched

#### Scenario: Eselsohr can’t fetch titles
- **WHEN** a holder opens an add form of a server that can’t fetch titles
- **THEN** the browser submits the form only with a title, and an addition without one receives 422

## MODIFIED Requirements

### Requirement: Manual article addition
A holder with AddArticles on the whole collection SHALL be able to submit a manually entered URL and title, both validated before the addition.
The URL is required, and so is the title if Eselsohr can’t fetch titles.
When a value fails validation, the response to such a holder SHALL be 422 with its page, a message naming the field, and the submitted values filled back into the form as escaped text.
Any other holder MUST receive the same response for valid and invalid values, also while another connection writes to the collection.
A new article starts unread at revision zero.
Adding requires no Read permission, and with a title never fetches the URL.

#### Scenario: Add an article
- **WHEN** a holder with collection-wide AddArticles submits a valid URL and title
- **THEN** the collection contains a new unread article with that URL and normalized title at revision zero

#### Scenario: Single-article holder
- **WHEN** a holder whose scope is one article submits an addition
- **THEN** the request is denied and nothing is inserted

#### Scenario: Invalid input
- **WHEN** a holder with collection-wide AddArticles submits a URL or title that fails validation, an empty URL, or, if Eselsohr can’t fetch titles, an empty title
- **THEN** nothing is inserted, and the 422 response names the field and shows the submitted values as text

#### Scenario: Denied addition during a write
- **WHEN** a holder without AddArticles, or with a revoked bearer, submits an addition while another connection holds the collection’s write lock without blocking readers
- **THEN** it receives the invalid-link response, not the response of a busy collection

### Requirement: Collection quota
The number of articles in a collection SHALL have a quota, which the operator sets for all collections, and a collection that has reached it is full.
A collection can exceed the quota after the operator lowers it or restores a backup, and counts as full until it is below the quota again.
The quota MUST NOT restrict any other operation than an addition or cause the deletion of an article.
An authorized addition to a full collection, with a valid URL and a valid title, or none if Eselsohr can fetch titles, MUST store nothing and SHALL receive 409 with the holder’s page, a message that the collection is full, and the submitted values filled back into the form as escaped text.
The quota is checked in the transaction that inserts the article, after the authorization and before the comparison with stored URLs, so a stored URL receives the same response, also for a holder with ReadArticles.
If the title has to be fetched, the quota is also checked before, so a full collection causes no request.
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

#### Scenario: Full collection and no title
- **WHEN** a holder with AddArticles submits a URL without a title to a full collection, and Eselsohr can fetch titles
- **THEN** it receives the response of a full collection, and nothing is fetched
