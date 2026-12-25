## MODIFIED Requirements

### Requirement: Articles on the bearer page
A holder whose grant has ReadArticles SHALL see the articles of the grant's scope on its page: the articles of the collection for a whole-collection grant, as a list of the unread and a list of all articles, and only the scoped article for a one-article grant.
Each article SHALL appear with its title as a link to its URL, the host of this URL, the day it was added, and its read state.
Articles SHALL appear newest first by creation time, and articles of the same time in an order that stays the same.
A holder without ReadArticles MUST see no article title, URL, read state, or count.

#### Scenario: Whole-collection reader
- **WHEN** a holder with ReadArticles on the whole collection opens every page of the list of all articles
- **THEN** they show every article in that collection exactly once and none from another collection

#### Scenario: Single-article reader
- **WHEN** a holder with ReadArticles on one article opens its page
- **THEN** the page shows that article and no other

#### Scenario: Holder without Read
- **WHEN** a holder without ReadArticles opens its page
- **THEN** the page shows no article contents

#### Scenario: Order
- **WHEN** a reader opens a list with articles added at different times
- **THEN** the most recently added article appears first

### Requirement: Stale edits rejected
Title and read-state edits SHALL compare the submitted revision with storage after authorization and reject a mismatch, even when the edit would change nothing.
A matching no-op MUST keep the revision unchanged.
A stale edit SHALL receive 409 with the holder’s page, which shows the stored article and offers the form again with the stored revision and any submitted title.
The message about a stale title stands at its form, and the message about a stale read state at the top of the page, with a link to the article if the page has a list.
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
- **THEN** the article stays unread, and the 409 response shows the new title and a message at the top of the page

#### Scenario: Edit a missing article
- **WHEN** a holder with both permissions on the whole collection submits a title for an article that the collection does not contain
- **THEN** nothing changes, and the 409 response says that the article no longer exists

#### Scenario: Matching no-op
- **WHEN** a holder submits the current title or read state with the current revision
- **THEN** the article and its revision are unchanged

## ADDED Requirements

### Requirement: Pages of a long list
The page of a whole-collection reader SHALL list at most 50 articles, and name the page number, the number of pages, and the neighboring pages if there is more than one.
A missing or malformed page number SHALL show the first page, and a number after the last page the last one.
When a reader adds a URL that the collection already contains, the message SHALL name the stored article and link to its place in the list of all articles, unless the collection is full.

#### Scenario: Collection with several pages
- **WHEN** a reader opens the list of all articles of a collection with 120 articles
- **THEN** the page shows the newest 50 and a link to older ones, and the third page shows the oldest 20

#### Scenario: Last page disappears
- **WHEN** a holder deletes the only article on the last page
- **THEN** it returns to the page before it

#### Scenario: Stored URL on another page
- **WHEN** a reader with AddArticles submits the URL of an article on the third page of all articles, and the collection is not full
- **THEN** the message contains the title of this article as a link to this page

### Requirement: Unread articles first
The page of a whole-collection reader SHALL list the unread articles unless its address asks for all articles.
It SHALL link to both lists, and show how many unread articles and how many articles the collection has.
The choice is part of the address, so a bookmark can open all articles; it only selects what is listed and hides nothing from the holder.

#### Scenario: Open a collection
- **WHEN** a reader opens its bearer URL
- **THEN** the list contains the unread articles of the collection and no others, newest first

#### Scenario: All articles
- **WHEN** a reader follows the link to all articles
- **THEN** the list contains the read and the unread articles, newest first

#### Scenario: Everything is read
- **WHEN** a reader opens a collection whose articles are all read
- **THEN** the page says that no article is unread and links to all articles

#### Scenario: Single-article reader
- **WHEN** a holder with ReadArticles on one article that has been read opens its page
- **THEN** the page shows that article, without a choice of lists, a page number, or a count

### Requirement: Folded forms
The forms that change the title of a listed article or delete it SHALL be folded until the holder opens them, and so SHALL the add form on a page whose collection has articles that the holder may read.
Every other form SHALL be visible at once, such as the form that changes the read state.
A fold MUST already be open when it contains a message about a rejected submission.
A deletion form SHALL ask the holder for a confirmation before the browser submits it.
The server does not check this confirmation, because it protects against a mistake and not against a client.

#### Scenario: Edit an article
- **WHEN** a holder with every article permission opens its page
- **THEN** it sees the button that changes the read state of each article, and the title and deletion forms only after unfolding them

#### Scenario: Rejected title
- **WHEN** a holder submits an invalid title
- **THEN** the forms of this article are unfolded and show the message and the submitted title

#### Scenario: Add-only holder
- **WHEN** a holder with only AddArticles opens its page
- **THEN** the add form is visible without unfolding it

#### Scenario: Empty collection
- **WHEN** the owner opens a collection without articles
- **THEN** the add form is visible without unfolding it

#### Scenario: Deletion without a confirmation
- **WHEN** a holder presses the button that deletes an article without confirming the deletion
- **THEN** the browser asks for the confirmation and sends nothing

### Requirement: Return to the same place
After an edit or a deletion, a whole-collection reader SHALL return to the list and the page number of the form it submitted, at the same article or, if the submission removed it from the list, at its neighbor.
The neighbor is the next article of the list, or the previous one if there is no next one.
Both are chosen when the page with the form is rendered, so a reader starts at the top of the page if the article is no longer on it.
After an addition, whether it was applied or not, the reader SHALL return to the first page of the same list.
When an edit is not applied, the page MUST list the edited article with its form, also if the submitted list or page number would leave it out.
If this article no longer exists, the page shows the submitted list and page number.
A message about a read state or a missing article stands at the top of the page, where the reader then starts.

#### Scenario: Read one article after the other
- **WHEN** a holder marks the thirtieth article of the unread list as read
- **THEN** it returns to the unread list at the article that followed it

#### Scenario: Rejected title of an article that was read meanwhile
- **WHEN** a holder submits an outdated title form from the unread list after the article was marked as read elsewhere
- **THEN** the conflict response lists this article among all articles, with the submitted title in its form
