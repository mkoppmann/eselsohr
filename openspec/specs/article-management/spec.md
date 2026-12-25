# article-management Specification

## Purpose
Defines what holders see and can do with articles on their bearer page: listing articles, adding them manually, changing their titles and read state, and deleting them.

## Requirements

### Requirement: Articles on the bearer page
A holder whose grant has ReadArticles SHALL see the articles of the grant's scope on its page: every article of the collection for a whole-collection grant, and only the scoped article for a one-article grant.
Articles SHALL appear newest first by creation time.
A holder without ReadArticles MUST see no article title, URL, read state, or count.

#### Scenario: Whole-collection reader
- **WHEN** a holder with ReadArticles on the whole collection opens its page
- **THEN** the page shows every article in that collection and none from another collection

#### Scenario: Single-article reader
- **WHEN** a holder with ReadArticles on one article opens its page
- **THEN** the page shows that article and no other

#### Scenario: Holder without Read
- **WHEN** a holder without ReadArticles opens its page
- **THEN** the page shows no article contents

#### Scenario: Order
- **WHEN** a reader opens a page whose collection has articles added at different times
- **THEN** the most recently added article appears first

### Requirement: Manual article addition
A holder with AddArticles on the whole collection SHALL be able to submit a manually entered URL and title, both required and validated before the addition.
When a value fails validation, the response to such a holder SHALL be 422 with its page, a message naming the field, and the submitted values filled back into the form as escaped text.
Any other holder MUST receive the same response for valid and invalid values, also while another connection writes to the collection.
A new article starts unread at revision zero.
Adding requires no Read permission and never fetches the URL.

#### Scenario: Add an article
- **WHEN** a holder with collection-wide AddArticles submits a valid URL and title
- **THEN** the collection contains a new unread article with that URL and normalized title at revision zero

#### Scenario: Single-article holder
- **WHEN** a holder whose scope is one article submits an addition
- **THEN** the request is denied and nothing is inserted

#### Scenario: Invalid input
- **WHEN** a holder with collection-wide AddArticles submits a URL or title that is empty or fails validation
- **THEN** nothing is inserted, and the 422 response names the field and shows the submitted values as text

#### Scenario: Denied addition during a write
- **WHEN** a holder without AddArticles, or with a revoked bearer, submits an addition while another connection holds the collection’s write lock without blocking readers
- **THEN** it receives the invalid-link response, not the response of a busy collection

### Requirement: Duplicate URLs
Adding a URL whose canonical rendering matches an article already in the collection SHALL store no second article and leave the existing article unchanged.
To a holder with ReadArticles, whose grant covers the whole collection because it may add, the response SHALL be 409 with its page, a message that the collection already contains the URL, and the submitted values filled back into the form as escaped text.
To a holder without ReadArticles, the response MUST NOT differ according to whether such an article exists, except that a nearly full disk can reject only a new URL.

#### Scenario: Reader adds a stored URL
- **WHEN** a holder with ReadArticles and AddArticles submits a URL that the collection already contains, with a different title
- **THEN** the collection still contains one article with that URL and its old title, and the 409 response says so and shows the submitted title in the form

#### Scenario: Add-only holder submits a stored URL
- **WHEN** a holder with only AddArticles submits a URL that the collection already contains, with a different title
- **THEN** the receipt matches the receipt for a new article, and the stored article's title, read state, and revision are unchanged

### Requirement: Add-only receipt
After an addition that is not rejected, the holder SHALL return to its page with a fixed notice that the submission was received.
The receipt MUST NOT disclose existing titles, article counts, other article details, or reusable read authority, and submitting an article MUST NOT issue read authority to the submitter.

#### Scenario: Add-only contributor
- **WHEN** a holder with only AddArticles submits an article
- **THEN** the page shows the notice and the add form, without any stored article, count, or bearer URL with Read

### Requirement: Title edit
The page SHALL offer a title form for each listed article when the grant has ReadArticles and ChangeTitles.
A title change MUST be denied without ReadArticles, and a successful change redirects to the holder's page.
When the title fails validation, the response SHALL be 422 with the holder’s page, a message at the article, and the submitted title and revision filled back into its form as escaped text.
The title is validated before the article and its revision are compared with storage, so an invalid title receives 422 whatever they are, with a notice if the article no longer exists.
A holder who may not change the article’s title MUST receive the same response for a valid and an invalid title, also while another connection writes to the collection.

#### Scenario: Title change without Read
- **WHEN** a holder with ChangeTitles but without ReadArticles submits a title change
- **THEN** the request is denied and the article is unchanged

#### Scenario: Authorized title change
- **WHEN** a holder with both permissions submits a new valid title with the current revision
- **THEN** the title changes, the revision increments once, and the response redirects to the holder's page

#### Scenario: Invalid title
- **WHEN** a holder with both permissions submits an empty title
- **THEN** the article is unchanged, and the 422 response shows the message and the submitted title in that article’s form

#### Scenario: Article outside the scope of an editor
- **WHEN** a holder with both permissions on one article submits a valid or an invalid title for another article
- **THEN** the request is denied and the other article is unchanged

### Requirement: Read-state edit
The page SHALL offer a read-state form for each listed article when the grant has ReadArticles and ChangeReadState.
The form offers the opposite of the stored read state.
A read-state change MUST be denied without ReadArticles, and a successful change redirects to the holder's page.
A holder who may not change the article’s read state MUST receive the same response whatever the stored article and revision are, also while another connection writes to the collection.

#### Scenario: Mark an article read
- **WHEN** a holder with both permissions marks an unread article read with the current revision
- **THEN** the article becomes read and its revision increments once

#### Scenario: Read-state change without Read
- **WHEN** a holder with ChangeReadState but without ReadArticles submits a read-state change
- **THEN** the request is denied and the article is unchanged

#### Scenario: Read state of an article outside the scope
- **WHEN** a holder with both permissions on one article submits a read-state change for another article
- **THEN** the request is denied and the other article is unchanged

### Requirement: Stale edits rejected
Title and read-state edits SHALL compare the submitted revision with storage after authorization and reject a mismatch, even when the edit would change nothing.
A matching no-op MUST keep the revision unchanged.
A stale edit SHALL receive 409 with the holder’s page, which shows the stored article with a message and offers the form again with the stored revision and any submitted title.
An authorized and valid edit of an article that no longer exists SHALL receive 409 and the holder’s page with a notice.
A malformed article identifier, revision, or read state, and an out-of-range revision of an authorized and valid edit, SHALL receive 400.

#### Scenario: Stale form
- **WHEN** a holder submits an edit form whose revision is older than the stored revision
- **THEN** the edit is rejected as a conflict and the article is unchanged

#### Scenario: Submit a stale title again
- **WHEN** a holder submits the title form of the conflict response unchanged
- **THEN** the submitted title replaces the title that the response showed

#### Scenario: Stale read state
- **WHEN** a holder marks an article read whose title has changed since the page was loaded
- **THEN** the article stays unread, and the 409 response shows the new title and a message at the article

#### Scenario: Edit a missing article
- **WHEN** a holder with both permissions on the whole collection submits a title for an article that the collection does not contain
- **THEN** nothing changes, and the 409 response says that the article no longer exists

#### Scenario: Matching no-op
- **WHEN** a holder submits the current title or read state with the current revision
- **THEN** the article and its revision are unchanged

### Requirement: Article deletion
The page SHALL offer a deletion form for each listed article when the grant has ReadArticles and DeleteArticles, and one form without article contents when the grant has DeleteArticles without ReadArticles on one article.
Deleting requires DeleteArticles on the target article but not ReadArticles, and takes no revision.
A holder whose grant covers the whole collection MUST receive the same response for a stored and an already missing article, except that the deletion of a stored one can fail where the other succeeds while storage can’t be written, for example on a full disk.
A link limited to the article is invalid after the deletion, like any other revoked link.
The response MUST NOT disclose the article's title, URL, or read state.
A holder who may not delete the article MUST receive the same response whether or not it exists, also while another connection writes to the collection.
A malformed article identifier SHALL receive 400.

#### Scenario: Delete without Read
- **WHEN** a holder with only DeleteArticles on one article opens its page and submits the deletion
- **THEN** the page shows no article contents, the article is removed, and the response redirects to the deletion notice

#### Scenario: Holder without Delete
- **WHEN** a holder without DeleteArticles submits a deletion
- **THEN** the request is denied and the article remains

#### Scenario: Article outside the holder's scope
- **WHEN** a holder with DeleteArticles on one article submits the deletion of another article
- **THEN** the request is denied and the other article remains

#### Scenario: Article already deleted
- **WHEN** a holder with DeleteArticles on the whole collection submits the deletion of an article that no longer exists
- **THEN** the response is the same as for a deletion that removed an article

#### Scenario: Owner deletes an article
- **WHEN** the owner deletes an article from its page
- **THEN** the article is removed and the response redirects to the owner's page
