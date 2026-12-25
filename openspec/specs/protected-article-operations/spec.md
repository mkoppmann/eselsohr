# protected-article-operations Specification

## Purpose
The operations that authenticate a presented bearer, check its current authority, and apply exactly the checked request in one SQLite transaction: describing the grant, reading, adding, editing, and deleting articles, issuing, listing, and revoking links, and deleting the collection.

## Requirements

### Requirement: Named protected operations
Describing the presented grant, reading an article, listing a page of articles, previewing an addition, adding an article, changing the title and tags of an article, changing its read state, deleting an article, issuing a link, listing links, revoking a link, and deleting the collection SHALL each run as a named operation in a transaction of its own, which authenticates the bearer, checks its authority, and executes the request.
Every call MUST load the authority again, and there is no generic framework for authorized actions.

#### Scenario: Repeated reads reload authority
- **WHEN** the same bearer reads twice and its grant is revoked between the calls
- **THEN** the second read is denied

### Requirement: Current authority inside the transaction
In its transaction, an operation SHALL check the collection’s identity and schema version, find the grant of the bearer, load its ancestors up to the only root, take the time once, and decide by the operation policy.
The number of rows that are loaded for this MUST be bounded, whatever is stored, and an operation on one article loads no other article.

#### Scenario: A delegated reader at maximum depth
- **WHEN** a grant at depth four with valid ancestors and ReadArticles reads within its scope
- **THEN** the read succeeds

#### Scenario: An expired ancestor
- **WHEN** the deadline of any ancestor is at or before the time of the operation
- **THEN** the operation is denied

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

### Requirement: Durable writes
A write SHALL require SQLite’s DELETE journal mode, synchronize the database, the journal, and their directory, and overwrite deleted content, and it fails if one of these settings is not in effect.
It MUST NOT convert a database that uses another journal mode.
Durability after a power loss and secure erasure are not verified, and on macOS `fsync` does not make the drive flush its cache.

#### Scenario: A database with a write-ahead log
- **WHEN** a title change runs on a database in WAL mode
- **THEN** it fails without changing the journal mode or the article

### Requirement: Commit and rollback
An operation SHALL report success only after its commit, and a failure, an unexpected exception, or a cancellation before then rolls back everything it changed, also while the commit waits for another connection.
Exceptions and cancellation propagate after the rollback.
A cancellation that arrives while SQLite writes the commit, or before the operation returns, propagates although the change is stored, so its caller can’t tell whether the change was applied.
If the disk fails while SQLite finishes the commit, the operation can also report a fault although the change is stored.

#### Scenario: Cancellation after an update
- **WHEN** a title change is cancelled after its update but before the commit
- **THEN** the title and revision are both rolled back

#### Scenario: The commit reports contention
- **WHEN** another connection reads the database for longer than the commit waits
- **THEN** the operation reports the collection as busy, and no change persists

#### Scenario: Cancellation while the commit waits
- **WHEN** a title change is cancelled while its commit waits for another connection that reads the database
- **THEN** the article is unchanged, and other connections can use the database again

#### Scenario: Cancellation after a deletion
- **WHEN** a deletion is cancelled after it removed the article but before the commit
- **THEN** the article and the grants scoped to it still exist

### Requirement: Short waits for other connections
An operation that another connection blocks SHALL wait for a short, limited time when it starts and again when it commits, before it reports the collection as busy.
Its authorization MUST follow the wait for its start, so that it uses the grants, the time, and the articles after that wait.
A commit that waits keeps other writes and new reads out, so only the reads in progress delay it.
A grant that expires during this second wait still counts, because the time is taken once.
A wait MUST NOT occupy an operating system thread, and a cancellation ends it.

#### Scenario: A commit during a read
- **WHEN** a title change commits while another connection reads the database
- **THEN** it admits no new reads, waits for this one to end, and succeeds

#### Scenario: Expiry during the wait
- **WHEN** a grant expires while its title change waits for the write lock
- **THEN** the title change is denied

### Requirement: Error categories
Errors SHALL contain no submitted or stored values.
An unknown bearer, a missing ancestor, a rejected chain, and a refused operation are denials; malformed or duplicate rows and inconsistent roots are corruption; a database that stays blocked is busy; and every other storage failure is a fault.

#### Scenario: A duplicate article row
- **WHEN** storage returns two rows for one article identifier
- **THEN** the operation reports corruption

### Requirement: Ordering with revocation
Authorization and article access SHALL see the same database state.
An operation that is ordered before a revocation may finish, and one that is authorized after the revocation commits MUST fail.

#### Scenario: Revocation commits first
- **WHEN** the revocation of an ancestor commits before a title change acquires the write lock
- **THEN** the title change is denied

#### Scenario: Two competing edits
- **WHEN** two connections change the title of an article at the same revision
- **THEN** one of them succeeds, and the other waits for it and then conflicts, or is busy if the first one takes longer than the wait

### Requirement: Caller contract
The caller SHALL use the connection for nothing else during the operation, supply a trusted clock, and leave the code that opened the connection after a failure, which closes it.
It neither closes the connection itself nor keeps it afterward.
An operation rejects a connection with an active transaction and leaves that transaction unchanged.
The types do not enforce the rest of this contract.

#### Scenario: A caller-owned transaction
- **WHEN** an operation is called on a connection inside an active transaction
- **THEN** it fails, and the caller’s changes are neither committed nor rolled back

### Requirement: Describing the presented grant
A grant description SHALL require only a valid chain for the presented bearer and return the permissions, scope, and expiration of its grant, the permissions that a link below it could have, and the time at which the chain was checked.
It leaves out the permissions about links where they have no effect, as the [application-store spec](../application-store/spec.md) defines.
It MUST NOT return the grant’s petname or depth, its ancestors, or any other grant.

#### Scenario: Describe an add-only grant
- **WHEN** a valid grant with only AddArticles requests its description
- **THEN** it receives AddArticles, whole-collection scope, and its expiration

#### Scenario: Describe an expired grant
- **WHEN** the deadline of the presented grant is at or before the time of the operation
- **THEN** the operation is denied

### Requirement: Adding an article
An authorized addition to a collection with as many articles as the quota, or more, SHALL store nothing and report that the collection is full, before it compares the URL with the stored ones.
Any other authorized addition SHALL insert a new unread article at revision zero with a fresh random identifier, unless the collection already stores the canonical URL, in which case it changes no stored value.
The result tells a new and a stored URL apart only if the acting grant has ReadArticles, and the additions of both write to the collection file, because a commit without a write is so fast that it reveals a stored URL.
The operation fetches nothing.
Its sealed request holds the validated URL and title, while the quota comes from the caller like the clock.

#### Scenario: Add a new URL
- **WHEN** an authorized addition submits a URL the collection does not store
- **THEN** one unread article with that URL and title exists at revision zero after commit

#### Scenario: Add a stored URL
- **WHEN** an authorized addition submits a URL the collection already stores, with another title
- **THEN** the stored article’s title, read state, and revision are unchanged

#### Scenario: Result for an add-only grant
- **WHEN** a grant with only AddArticles adds a new URL and then a stored one
- **THEN** both results are the same, and both additions have written to the collection file

#### Scenario: Add without whole-collection scope
- **WHEN** a one-article grant holding AddArticles requests an addition
- **THEN** the operation is denied and inserts nothing

#### Scenario: Add to a full collection
- **WHEN** an authorized addition submits a new or a stored URL to a collection with as many articles as the quota
- **THEN** the operation reports that the collection is full and writes nothing

#### Scenario: Two additions for the last free place
- **WHEN** two connections add different URLs to a collection with one free place
- **THEN** one of them succeeds, and the other waits for it and then finds the collection full, or is busy if the first one takes longer than the wait

### Requirement: Changing the read state
A read-state change SHALL follow the rules of a title change with ReadArticles and ChangeReadState, and its sealed request holds the article, the state, and the expected revision.

#### Scenario: Read-state change without Read
- **WHEN** a grant with ChangeReadState but without ReadArticles requests a read-state change
- **THEN** the operation is denied and the article is unchanged

#### Scenario: Mark read at the current revision
- **WHEN** an authorized read-state change marks an unread article read with its current revision
- **THEN** the article is read and its revision is incremented once

### Requirement: Deleting an article
A deletion SHALL remove the article of its sealed request, together with the grants scoped to it and their descendants.
It takes no revision, and a deletion that succeeds returns the same result whether or not the article existed.

#### Scenario: Delete without Read
- **WHEN** a grant holding only DeleteArticles on an article deletes it
- **THEN** the article and the grants scoped to it, including the presented grant, no longer exist after commit

#### Scenario: Delete a missing article
- **WHEN** a whole-collection grant holding DeleteArticles deletes an article that does not exist
- **THEN** the operation returns the same result as a deletion that removed an article

### Requirement: Listing links
A list of links SHALL require that the acting grant can inspect links, which is checked before any link is loaded.
It selects only links below the acting grant, and the operation policy MUST decide about each of them with its whole path, so that a mistake in the selection fails the list instead of revealing another grant.
It selects the title of an article only if the acting grant may read this article.
A malformed link, or one that exceeds its parent, fails every list that would contain it, and no other.
Apart from their types and text encoding, the loaded values are validated after the transaction has ended, so that this delays no other connection.

#### Scenario: Grant without InspectLinks
- **WHEN** a grant without InspectLinks lists links while a link below it is malformed
- **THEN** the operation is denied and doesn’t report corruption

#### Scenario: Expired links
- **WHEN** a link below the acting grant and the links below it have expired
- **THEN** the list contains all of them

#### Scenario: Link that exceeds its parent
- **WHEN** storage contains a link with a permission that its parent lacks
- **THEN** a list of the links above it reports corruption

### Requirement: Revoking a link
A revocation SHALL require that the acting grant can revoke links, which is checked before the selected link is looked up, and delete exactly the link of its sealed request together with everything below it.
The operation policy MUST decide about this link with the path to the root that the same transaction has loaded.
If this path is malformed, the operation reports corruption and changes nothing.
If the link doesn’t exist, the operation succeeds and changes nothing.
A holder with RevokeLinks can therefore tell a missing link from one that it may not revoke, but only if it already knows the random identifier.

#### Scenario: Revoke a link with links below it
- **WHEN** a grant with RevokeLinks revokes a link below it that has children of its own
- **THEN** the link and everything below it no longer exist after commit, and every other grant is unchanged

#### Scenario: Revoke a grant that is not below
- **WHEN** a grant revokes itself, one of its ancestors, or a sibling
- **THEN** the operation is denied and nothing changes

#### Scenario: Grant without RevokeLinks
- **WHEN** a grant without RevokeLinks revokes a link, whether it exists or not
- **THEN** the operation is denied

#### Scenario: Operation that waits for a revocation
- **WHEN** an edit, an issuance, a list, or a revocation with a link waits while a revocation of this link or of an ancestor commits
- **THEN** it is denied

#### Scenario: Link with a malformed path
- **WHEN** storage contains a link with a later deadline than its parent, and a grant above both revokes it
- **THEN** the operation reports corruption and changes nothing, while a revocation of the parent succeeds

#### Scenario: Cancelled revocation
- **WHEN** a revocation is cancelled after the deletion but before the commit
- **THEN** the link and everything below it still exist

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
