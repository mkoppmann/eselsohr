## MODIFIED Requirements

### Requirement: Named protected operations
Describing the presented grant, reading an article, listing a page of articles, previewing an addition, adding an article, changing the title and tags of an article, changing its read state, deleting an article, issuing a link, listing links, revoking a link, and deleting the collection SHALL each run as a named operation in a transaction of its own, which authenticates the bearer, checks its authority, and executes the request.
Every call MUST load the authority again, and there is no generic framework for authorized actions.

#### Scenario: Repeated reads reload authority
- **WHEN** the same bearer reads twice and its grant is revoked between the calls
- **THEN** the second read is denied

## ADDED Requirements

### Requirement: Previewing an addition
A preview SHALL be decided like an addition and return what this addition would return for the URL of the sealed request, in a transaction that writes nothing.
It compares the URL with the stored ones only if the collection has a free place and the acting grant has ReadArticles, so that without this permission the time can’t reveal a stored URL either.
Like the time of an addition, that of a preview depends on the number of articles.
The result authorizes nothing, and an addition checks everything again.

#### Scenario: Preview without Add
- **WHEN** a grant without AddArticles, or with it on one article only, previews an addition
- **THEN** the operation is denied before the articles are counted

#### Scenario: Preview for a full collection
- **WHEN** an authorized preview names a new or a stored URL while the collection has as many articles as the quota
- **THEN** it reports that the collection is full

#### Scenario: Preview of a stored URL
- **WHEN** a grant with only AddArticles previews a new URL and then a stored one
- **THEN** both previews run the same statements, and their results are the same
