## MODIFIED Requirements

### Requirement: Sealed requests
The authorization SHALL seal the exact inputs of an operation in a private request, which is the only source of target and values for its execution, such as the article of a read, the page and the limits of a list, or the article, the new title and tags, and the expected revision of an edit.
A sealed request MUST only be executable in the transaction that checked it, and a read transaction can’t execute writes.
The storage component exposes neither the connection nor the context of a transaction, nor a way to run a single action outside it.
A seal is neither a reusable token nor a proof of single use.

#### Scenario: Execute exactly the checked request
- **WHEN** a title change is authorized for one article and title, and another request is checked in the same transaction
- **THEN** executing the first one still uses its own article, title, and expected revision

#### Scenario: Forge or move a request
- **WHEN** code outside the authorization constructs a sealed request or uses one from another transaction
- **THEN** it does not compile

### Requirement: Changing a title
One operation SHALL change the title of an article, its tags, or both, so that both have one revision.
It requires ReadArticles, ChangeTitles for a new title, and ChangeTags for new tags, checked at the same time, and changes nothing unless all of them are granted.
It SHALL look at the submitted revision and the article only after the authorization, so that a denied request learns nothing about either.
A submitted revision supplies no authority, and one that storage can’t represent is reported as invalid.

#### Scenario: Title and tags together
- **WHEN** an authorized edit names a new title and other tags at the current revision
- **THEN** the article has both, and its revision is incremented once

#### Scenario: Only the tags
- **WHEN** a grant with ReadArticles and ChangeTags submits other tags at the current revision
- **THEN** the tags change, the title stays, and the revision is incremented once

#### Scenario: One permission is missing
- **WHEN** a grant with ReadArticles and only one of ChangeTitles and ChangeTags submits a new title and other tags
- **THEN** the operation is denied, and the article keeps its title, tags, and revision

#### Scenario: Revision check after authorization
- **WHEN** a grant without ChangeTitles submits an out-of-range revision
- **THEN** the operation is denied instead of reporting the revision

#### Scenario: A missing article
- **WHEN** an authorized edit names an article that does not exist
- **THEN** it reports that the article was not found

### Requirement: Revision conflicts and increments
An edit of the title, the tags, or the read state SHALL report a conflict when the submitted revision differs from the stored one, even if the article would stay the same.
At the stored revision, an edit that changes nothing writes nothing, and any other increments the revision once.
At the largest revision, an edit that changes the article MUST be rejected.

#### Scenario: A stale no-op
- **WHEN** a title change submits an older revision with the current title
- **THEN** it reports a conflict

#### Scenario: Retrying a completed change
- **WHEN** a request that already changed the article is repeated with its original revision
- **THEN** it reports a conflict and changes nothing

#### Scenario: A stale read-state change
- **WHEN** a read-state change submits an older revision with the current read state
- **THEN** it reports a conflict

### Requirement: Deleting the collection
The deletion of the collection SHALL require that the acting grant is the root, and delete every article, tag, grant, and permission in its transaction, also malformed ones and those that refer to nothing.
The identity and the schema version stay, and the operation MUST NOT remove or replace the file.

#### Scenario: Link with every permission
- **WHEN** a grant below the root deletes the collection, whatever its permissions are
- **THEN** the operation is denied and nothing changes

#### Scenario: Operation that waits for the deletion
- **WHEN** an addition or any other operation with a link of the collection waits while the deletion commits
- **THEN** it is denied, and the collection stays without articles and grants

#### Scenario: Operation that began before the deletion
- **WHEN** an addition or any other operation began before the deletion
- **THEN** it finishes, and the deletion removes what it stored

#### Scenario: Cancelled deletion
- **WHEN** a deletion is cancelled while its commit waits for another connection
- **THEN** every article and every grant still exists

## ADDED Requirements

### Requirement: Limited lists
A list SHALL be limited to the articles with one tag, to those that contain a text in their title or in the first 500 characters of their URL, or to both, if its sealed request says so.
The text is compared without regard to case, by Unicode’s case folding, while composed and decomposed letters stay different, and so do a letter and its percent-encoded form in a URL.
Only its first 100 code points count, their whitespace is normalized like that of a title, and a text that then shows nothing or contains a character that no title can contain limits nothing.
The tag and the text only reach SQLite as parameters, and none of their characters has a special meaning.

#### Scenario: Search for a title with an umlaut
- **WHEN** a holder searches for `über` and the collection contains the title `Über Straßen`
- **THEN** the list contains this article

#### Scenario: Text from the keyboard of a phone
- **WHEN** a holder searches for `haskell ` with a space at the end
- **THEN** the list contains the articles whose titles or URLs contain `haskell`

#### Scenario: Search for a part of an address
- **WHEN** a holder searches for `Example.org/News`
- **THEN** the list contains the articles whose URLs contain `example.org/news`, whatever the case of its letters is

#### Scenario: Characters with a meaning in SQL patterns
- **WHEN** a holder searches for `100%` or `[a]*`
- **THEN** the list contains only articles whose title or URL contains exactly this text
