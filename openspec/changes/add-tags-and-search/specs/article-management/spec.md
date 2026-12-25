## ADDED Requirements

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

## MODIFIED Requirements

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
