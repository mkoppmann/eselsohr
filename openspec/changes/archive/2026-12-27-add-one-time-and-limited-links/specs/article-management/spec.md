## ADDED Requirements

### Requirement: Page of a link with limited additions
The page of a holder with limited additions SHALL say at the add form how many articles the link can still add at most, and once it is used up, say so in place of the form.
A submission after that MUST receive 409 and this page, which adds that nothing was stored now, and that another submission used the last addition, maybe the first click of a double click or one by someone else with the link.
The submitted URL and title stand in read-only fields, so they can’t pass for text of the page.

#### Scenario: Double click with a link for one article
- **WHEN** a browser submits an article twice through a link that can add one, and only shows the second response
- **THEN** the page says that the link is used up and explains the double click, and the article is stored once

## MODIFIED Requirements

### Requirement: Rejected submissions
A permitted addition or edit that is rejected SHALL change nothing and receive the holder’s page with a message about the reason.
The status is 409 for any addition by a used-up link, otherwise 422 if a value is invalid, whose field the message names, and otherwise 409 if the collection is full, a holder with ReadArticles adds a stored URL, or the edited article has changed or is gone.
Unless the article is gone, the submitted texts MUST appear again, escaped and in their form if there is one.

#### Scenario: Invalid title
- **WHEN** a holder submits an empty title for an article
- **THEN** the article is unchanged, and the 422 response shows a message and the submitted title in the form of this article

#### Scenario: Edit a missing article
- **WHEN** a holder submits a valid title for an article that was deleted
- **THEN** nothing changes, and the page of the 409 response starts with a message that the article no longer exists

### Requirement: Duplicate URLs
Adding a URL that the collection already contains, compared in canonical form, SHALL store nothing and leave the existing article unchanged.
Unless the collection is full or the link used up, a holder with ReadArticles gets a message that names this article and links to its place in the list of all articles.
For any other holder, the response MUST be the same as for a new URL, except that a nearly full disk can reject only a new one, and that only a new one takes a place of the quota.

#### Scenario: Stored URL with another title
- **WHEN** a holder with only AddArticles submits a stored URL with another title
- **THEN** the response is the one for a new article, and the stored article keeps its title, read state, and revision

### Requirement: Add-only receipt
After an addition that is not rejected, the holder SHALL return to its page with a fixed notice that the submission was received.
Without ReadArticles, this page MUST NOT reveal titles, tags, counts, or anything else about the stored articles.
An addition never gives the holder a way to read articles, not even its own.

#### Scenario: Add-only contributor
- **WHEN** a holder with only AddArticles and no limit submits an article
- **THEN** the page shows the notice and the add form, without any article, count, or link with ReadArticles

### Requirement: Collection quota
The operator sets one quota for all collections, the number of articles that each can hold, and one that has reached it is full until it is below it again.
Unless the link is used up, a permitted and valid addition to a full collection MUST store and fetch nothing, and its response SHALL say that the collection is full, the same for a stored and a new URL.
The quota never restricts anything else or deletes an article, even if the operator lowers it or restores a backup with more articles.

#### Scenario: Last free place
- **WHEN** two additions with different URLs compete for the last free place
- **THEN** the collection stores at most one of them

#### Scenario: Stored URL in a full collection
- **WHEN** a holder submits a stored and a new URL to a full collection
- **THEN** both responses are the same except for the submitted values, also for a holder with ReadArticles
