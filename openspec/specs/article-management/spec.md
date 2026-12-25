# article-management Specification

## Purpose
Defines what holders see and can do with articles on their bearer page: listing all articles or only those with a tag or a searched text, adding them with an entered or a fetched title, changing their titles, tags, and read state, and deleting them.

## Requirements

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

### Requirement: Add-only receipt
After an addition that is not rejected, the holder SHALL return to its page with a fixed notice that the submission was received.
The receipt MUST NOT disclose existing titles, article counts, other article details, or reusable read authority, and submitting an article MUST NOT issue read authority to the submitter.

#### Scenario: Add-only contributor
- **WHEN** a holder with only AddArticles submits an article
- **THEN** the page shows the notice and the add form, without any stored article, count, or bearer URL with Read

### Requirement: Title edit
The page SHALL offer a form for each listed article when the grant has ReadArticles and ChangeTitles or ChangeTags, with a field for the title, the tags, or both, as these permissions allow.
The tags stand in this field separated by commas, and an empty one removes them.
A submission SHALL change what its fields name and nothing else, and a successful one redirects to the holder's page.
A submission without either field, or with one of them repeated, SHALL receive 400.
When the title or the tags fail validation, neither changes, and the response SHALL be 422 with the holder’s page, a message at the article that names the field, and the submitted values and revision filled back into its form as escaped text.
Both are validated before the article and its revision are compared with storage, so an invalid one receives 422 whatever these are, with a notice if the article no longer exists.
A submission that names something which the holder may not change MUST be denied and change nothing, with the same response for valid and invalid titles and tags, also while another connection writes to the collection.

#### Scenario: Title change without Read
- **WHEN** a holder with ChangeTitles but without ReadArticles submits a title change
- **THEN** the request is denied and the article is unchanged

#### Scenario: Authorized title change
- **WHEN** a holder with ReadArticles and ChangeTitles submits a new valid title with the current revision
- **THEN** the title changes, the tags stay, the revision increments once, and the response redirects to the holder's page

#### Scenario: Invalid title
- **WHEN** a holder with ReadArticles and ChangeTitles submits an empty title
- **THEN** the article is unchanged, and the 422 response shows the message and the submitted title in that article’s form

#### Scenario: Change the tags
- **WHEN** a holder with ReadArticles and ChangeTags submits `Haskell, security` as the tags of an article with the current revision
- **THEN** the article appears with the tags `haskell` and `security` and its old title, and its revision increments once

#### Scenario: Change title and tags
- **WHEN** a holder with ReadArticles, ChangeTitles, and ChangeTags submits a new title and other tags with the current revision
- **THEN** both change, and the revision increments once

#### Scenario: Tags without the permission
- **WHEN** a holder with ReadArticles and ChangeTitles, but without ChangeTags, submits a new title together with valid or invalid tags
- **THEN** the request is denied in the same way, and neither the title nor the tags change

#### Scenario: Remove the tags
- **WHEN** a holder with ReadArticles and ChangeTags submits an empty field for tags with the current revision
- **THEN** the article has no tags, and its revision increments once

#### Scenario: Too many tags
- **WHEN** a holder with ReadArticles and ChangeTags submits eleven different tags
- **THEN** the article is unchanged, and the 422 response shows the message and the submitted values in the form of this article

#### Scenario: Article outside the scope of an editor
- **WHEN** a holder with ReadArticles and ChangeTitles on one article submits a valid or an invalid title for another article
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
Edits of the title, the tags, or the read state SHALL compare the submitted revision with storage after authorization and reject a mismatch, even when the edit would change nothing.
A matching no-op MUST keep the revision unchanged.
A stale edit SHALL receive 409 with the holder’s page, which shows the stored article and offers the form again with the stored revision and the submitted title or tags.
The message about a stale title or stale tags stands at its form, and the message about a stale read state at the top of the page, with a link to the article if the page has a list.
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
- **WHEN** a holder with ReadArticles and ChangeTitles on the whole collection submits a title for an article that the collection does not contain
- **THEN** nothing changes, and the 409 response says that the article no longer exists

#### Scenario: Matching no-op
- **WHEN** a holder submits the current title, tags, or read state with the current revision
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
It SHALL link to both lists, and show how many unread articles and how many articles the collection has or, if a tag or a searched text limits the lists, how many of them are within these limits.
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
The forms that change the title and tags of a listed article or delete it SHALL be folded until the holder opens them, and so SHALL the add form on a page whose collection has articles that the holder may read, also if none of them is within the limits of the list.
Every other form on the holder’s page SHALL be visible at once, such as the form that changes the read state.
A fold MUST already be open when it contains a message about a rejected submission.
The form that deletes an article SHALL ask the holder for a confirmation before the browser submits it.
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
After an edit or a deletion, a whole-collection reader SHALL return to the list, its limits, and the page number of the form it submitted, at the same article or, if a deletion or another read state removed it from the list, at its neighbor.
The neighbor is the next article of the list, or the previous one if there is no next one.
Both are chosen when the page with the form is rendered, so a reader starts at the top of the page if the article is no longer on it, such as after the removal of the tag that limits the list.
After an addition, whether it was applied or not, the reader SHALL return to the first page of the same list.
An addition that was applied ends the limits, because the new article may be outside of them, and any other keeps them.
When an edit is not applied, the page MUST list the edited article with its form, also if the submitted list, limits, or page number would leave it out.
If this article no longer exists, the page shows the submitted list, limits, and page number.
A message about a read state or a missing article stands at the top of the page, where the reader then starts.

#### Scenario: Read one article after the other
- **WHEN** a holder marks the thirtieth article of the unread list as read
- **THEN** it returns to the unread list at the article that followed it

#### Scenario: Mark an article with a tag as read
- **WHEN** a holder marks an article as read in the unread list of a tag
- **THEN** it returns to the unread list of this tag, at the article that followed

#### Scenario: Remove the tag that limits the list
- **WHEN** a holder removes a tag from an article in the list of this tag
- **THEN** it returns to the top of the list of this tag, which no longer contains the article

#### Scenario: Add an article from a limited list
- **WHEN** a holder adds an article from the list of a tag
- **THEN** it returns to the first page of the list without limits, which contains the new article

#### Scenario: Rejected title of an article that was read meanwhile
- **WHEN** a holder submits an outdated title form from the unread list after the article was marked as read elsewhere
- **THEN** the conflict response lists this article among all articles, with the submitted title in its form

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

### Requirement: Tags on the pages
Each article SHALL appear with its tags to everyone who may read it, and the page with the forms for links SHALL say so where it describes a permission to read.
A holder without ReadArticles MUST see no tag, and the response to an addition MUST NOT tell anything about tags.

#### Scenario: Link to one article
- **WHEN** a holder with ReadArticles on one article opens its page
- **THEN** the page shows the tags of this article, and neither the form for the search nor the tags of others

### Requirement: Filter and search
Once a collection has articles, the page of a whole-collection reader SHALL offer one form that limits both lists to the articles with a tag, chosen from the most used tags, and to those with a submitted text in the title or at the beginning of the URL.
The form MUST contain the tag that limits the list, even if it is not among the most used ones or no article has it anymore.
The page MUST say which tag and which text limit the list, offer a link that ends both limits, and tell a list without matches apart from an empty collection.
The limits are part of the address, stay in place when the holder changes the list or the page, and hide nothing from the holder.

#### Scenario: Choose a tag
- **WHEN** a reader chooses a tag in the form
- **THEN** the page lists the unread articles with this tag and shows how many unread articles and how many articles have it

#### Scenario: Search beyond ASCII
- **WHEN** a reader searches for `über` in the list of all articles
- **THEN** the page lists the articles whose titles contain `über` or `Über`

#### Scenario: Search without a match
- **WHEN** a reader searches for a text that no article contains
- **THEN** the page says that no article matches, and the add form stays folded

#### Scenario: Search within a rare tag
- **WHEN** a reader adds a searched text in the form while the list is limited to a tag that is not among the most used ones
- **THEN** the list is limited to both

#### Scenario: Add-only holder
- **WHEN** a holder with only AddArticles opens its page with a tag or a text in the address
- **THEN** the page is the same as without them

### Requirement: Addition without a title
If Eselsohr can fetch titles, a holder with AddArticles on the whole collection SHALL be able to add an article without a title.
A title that is empty or consists only of whitespace and invisible characters counts as none, unless it has more than 4,096 code points.
The article SHALL get the title of the page behind its URL as the [public-web-fetch spec](../public-web-fetch/spec.md) defines it, or the first 500 characters of the URL if there is none.
The add form MUST say this next to the field for the title, and that it can take a few seconds.
For a holder without ReadArticles, the response MUST be the same whichever of both became the title, although its time depends on the website and can hint at it.
If Eselsohr can’t fetch titles, the form requires one.

#### Scenario: Page with a title
- **WHEN** a holder submits the URL of a page without entering a title
- **THEN** the collection contains a new article with the title of the page, and the response is the one for an addition with a title

#### Scenario: Page without a title
- **WHEN** a holder submits `https://example.org/notes` without a title, and no title is found
- **THEN** the collection contains a new article with the title `https://example.org/notes`, and the response is the same as for a page with a title

#### Scenario: Long URL without a title
- **WHEN** a holder submits a URL of 501 characters without a title, and no title is found
- **THEN** the title consists of the first 500 characters, and the link contains the whole URL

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
