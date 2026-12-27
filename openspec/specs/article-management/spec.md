# article-management Specification

## Purpose
What holders see on the page of their link, and how they add, edit, and delete articles there.

## Requirements

### Requirement: Articles on the bearer page
A holder with ReadArticles SHALL see the articles within the scope of its link.
Each one appears with its title as a link to its URL, the host of this URL, its tags, the day it was added, and its read state.
The newest articles come first, and those of the same time have a fixed order.
A holder without ReadArticles MUST see none of this, and no count.

#### Scenario: Reader of the collection
- **WHEN** a holder with ReadArticles on the whole collection opens every page of the list of all articles
- **THEN** they show every article of this collection exactly once and none of another

#### Scenario: Reader of one article
- **WHEN** a holder with ReadArticles on one article, which has been read, opens its page
- **THEN** it shows this article and nothing about others, without lists, page numbers, counts, or a search

### Requirement: Unread articles first
The page of a reader of the whole collection SHALL list only the unread articles until the holder chooses the list of all articles, and link to both lists with the number of articles in each.
The choice is part of the address, so a bookmark can open all articles, and it hides nothing from the holder.

#### Scenario: Everything is read
- **WHEN** a reader opens a collection whose articles are all read
- **THEN** the page says that no article is unread and links to all articles

### Requirement: Pages of a long list
A list SHALL show at most 50 articles on a page, and if there are several pages, the number of this one, how many there are, and links to its neighbors.
A missing or malformed page number selects the first page, and a number after the last page the last one.

#### Scenario: Last page disappears
- **WHEN** a holder deletes the only article on the last page
- **THEN** it returns to the page before it

### Requirement: Filter and search
Once a collection has articles, a reader of the whole collection SHALL get a form that limits both lists to a tag, to a text in the title or at the beginning of the URL, or to both.
It offers the most used tags, and always the one that limits the list.
The page MUST name the limits, link to the lists without them, and tell a list without matches apart from an empty collection.
The limits are part of the address, stay when the holder changes the list or the page, and hide nothing from the holder.

#### Scenario: Search within a rare tag
- **WHEN** a reader searches in the list of a tag that is not among the most used ones
- **THEN** the list is limited to both

#### Scenario: Limits without ReadArticles
- **WHEN** a holder with only AddArticles opens its page with a tag or a text in the address
- **THEN** the page is the same as without them

### Requirement: Manual article addition
Unless its link has a limit of additions and none is left, so that it is used up, a holder with AddArticles on the whole collection SHALL be able to add an article with a URL and a title, also without ReadArticles.
The new article is unread and has revision zero.
An addition with a title never fetches the URL.

#### Scenario: Add an article
- **WHEN** a holder with only AddArticles on the whole collection submits a valid URL and title
- **THEN** the collection contains a new unread article with this URL and the normalized title at revision zero

### Requirement: Addition without a title
If Eselsohr can fetch titles, a holder MAY add an article without a title, and one that shows nothing counts as none.
The article SHALL then get the title of the page behind its URL, as the [public-web-fetch spec](../public-web-fetch/spec.md) defines it, or else the first 500 characters of the URL.
The add form MUST say so, and that this can take a few seconds.
Without ReadArticles, the response MUST NOT tell which of the two became the title, although its time can hint at it.

#### Scenario: Page without a title
- **WHEN** a holder submits `https://example.org/notes` without a title, and no title is found
- **THEN** the collection contains a new article with the title `https://example.org/notes`

#### Scenario: Invalid input
- **WHEN** a holder whose link isn’t used up submits an invalid URL without a title, or a title that breaks a rule, and Eselsohr can fetch titles
- **THEN** nothing is fetched or stored, and the response names only the invalid field

#### Scenario: Eselsohr can’t fetch titles
- **WHEN** a holder whose link isn’t used up submits an addition without a title to a server that can’t fetch titles
- **THEN** nothing is stored, and the response names the field for the title

### Requirement: Duplicate URLs
Adding a URL that the collection already contains, compared in canonical form, SHALL store nothing and leave the existing article unchanged.
Unless the collection is full or the link used up, a holder with ReadArticles gets a message that names this article and links to its place in the list of all articles.
For any other holder, the response MUST be the same as for a new URL, except that a nearly full disk can reject only a new one, and that only a new one takes a place of the quota.

#### Scenario: Stored URL with another title
- **WHEN** a holder with only AddArticles submits a stored URL with another title
- **THEN** the response is the one for a new article, and the stored article keeps its title, read state, and revision

### Requirement: Add-only receipt
After an addition that is not rejected, the holder SHALL return to its page with a notice that the article was added.
Without ReadArticles, the notice MUST leave open whether the collection already contained the URL, and this page MUST NOT reveal titles, tags, counts, or anything else about the stored articles.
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

### Requirement: Limits of add-only access
Add-only access SHALL NOT be described as perfect secrecy.
A holder without ReadArticles can fill the collection if its link can add enough articles, although the owner sees these additions, and so find out how many places were free and which URLs are stored.
If it knows the quota, it also knows the number of articles, and it can repeat this whenever a place becomes free, as long as its link can add articles.
The times of many additions also tell it roughly how many articles there are.

#### Scenario: Last free place as a probe
- **WHEN** a holder with only AddArticles and no limit submits a URL to a collection with one free place, and then a second one that is new
- **THEN** the second response says that the collection is full, unless the first URL was already stored

### Requirement: Title and tag edits
Each listed article SHALL have a form with a field for its title if the holder has ChangeTitles, and one for its tags if it has ChangeTags, both only with ReadArticles.
Commas separate the tags, and an empty field removes them.
An edit SHALL change exactly what its fields name, or nothing if one of them is invalid.
An edit that names something the holder may not change MUST be denied as a whole.

#### Scenario: Change title and tags
- **WHEN** a holder with all three permissions submits a new title and `Haskell, security` as the tags
- **THEN** the article has this title and the tags `haskell` and `security`, and its revision increments once

#### Scenario: Tags without the permission
- **WHEN** a holder without ChangeTags submits a new title together with valid or invalid tags
- **THEN** the request is denied in the same way, and neither the title nor the tags change

### Requirement: Read-state edit
Each listed article SHALL have a button that changes it to the opposite read state if the holder has ReadArticles and ChangeReadState.
Without both permissions, the change MUST be denied.

#### Scenario: Mark an article read
- **WHEN** a holder with both permissions marks an unread article read
- **THEN** the article becomes read, and its revision increments once

### Requirement: Stale edits rejected
An edit SHALL name the revision that the holder saw, and is rejected if the stored one differs, even if it would change nothing.
An edit that changes nothing at the stored revision MUST keep this revision.
The response to a stale edit shows the stored article, and its form names the stored revision, so submitting it again replaces what this page shows.
The form of an invalid edit instead keeps the revision that the holder saw, so that a change by someone else is still noticed.

#### Scenario: Stale title
- **WHEN** a holder submits a title after the article was marked as read elsewhere, and then submits the form of the response unchanged
- **THEN** the first submission changes nothing, and the second one changes the title

#### Scenario: Stale read state
- **WHEN** a reader of the collection marks an article read whose title has changed since the page was loaded
- **THEN** the article stays unread, and the page shows the new title and starts with a message that links to the article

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

### Requirement: Denied submissions
A holder who may not add, edit, or delete an article MUST receive the invalid-link response, whatever values it submits and whatever articles are stored, also while another connection writes, unless a storage fault prevents this check.
A malformed article identifier, revision, or read state, and an edit with neither a title nor tags or with one of them repeated, SHALL receive 400 instead.
So does a revision that is out of range, if the edit is permitted and valid.

#### Scenario: Denied addition during a write
- **WHEN** a holder without AddArticles submits an addition while another connection holds the write lock without blocking readers
- **THEN** it receives the invalid-link response, not the one of a busy collection

#### Scenario: Article outside the scope
- **WHEN** a holder with every permission on one article submits an edit or a deletion of another article, whether this one exists or not
- **THEN** the request is denied, and nothing changes

### Requirement: Article deletion
Deleting an article SHALL require DeleteArticles, but neither ReadArticles nor a revision, and ends the links that are limited to it.
Its form stands at each listed article that the holder may delete, and alone on the page of a link to one article without ReadArticles.
The response MUST NOT reveal the contents of the article or, to a holder for the whole collection, whether it was still stored, except that only the deletion of a stored one can fail while storage can’t be written.

#### Scenario: Delete without Read
- **WHEN** a holder with only DeleteArticles on one article opens its page and submits the deletion
- **THEN** the page shows nothing of the article, the article is removed, and the response leads to a notice about the deletion

### Requirement: Folded forms
The forms that change the title and tags of a listed article or delete it SHALL be folded until the holder opens them, and so is the add form if the holder can read articles of the collection, even if the list shows none.
A fold MUST be open if it contains a message about a rejected submission, and all other forms are visible at once.
Before a deletion, the browser SHALL ask for a confirmation, which the server doesn’t check, because it protects against a mistake and not against a client.

#### Scenario: Deletion without a confirmation
- **WHEN** a holder presses the button that deletes an article without confirming the deletion
- **THEN** the browser asks for the confirmation and sends nothing

### Requirement: Return to the same place
After an edit or a deletion, a reader of the whole collection SHALL return to the same page of the same list, at the article or, if a deletion or another read state removed it, at the next or else the previous one, and at the top if the page no longer contains this place.
After an addition, it returns to the first page of the list, without the limits if the article was added.
The page of a rejected edit MUST contain the edited article if it exists, even if the submitted list doesn’t.

#### Scenario: Read one article after the other
- **WHEN** a holder marks the thirtieth article of the unread list as read
- **THEN** it returns to the unread list at the article that followed it

#### Scenario: Remove the tag that limits the list
- **WHEN** a holder removes a tag from an article in the list of this tag
- **THEN** it returns to the top of this list, which no longer contains the article

### Requirement: Page of a link with limited additions
The page of a holder with limited additions SHALL say at the add form how many articles the link can still add at most, and once it is used up, say so in place of the form.
A submission after that MUST receive 409 and this page, which adds that nothing was stored now, and that another submission used the last addition, maybe the first click of a double click or one by someone else with the link.
The submitted URL and title stand in read-only fields, so they can’t pass for text of the page.

#### Scenario: Double click with a link for one article
- **WHEN** a browser submits an article twice through a link that can add one, and only shows the second response
- **THEN** the page says that the link is used up and explains the double click, and the article is stored once
