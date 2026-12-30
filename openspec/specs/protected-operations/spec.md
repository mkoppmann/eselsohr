# protected-operations Specification

## Purpose
How an operation checks the authority of a presented bearer and then does exactly what was checked, both in one SQLite transaction.

## Requirements

### Requirement: Named protected operations
Everything that a bearer permits SHALL be a named operation, such as adding an article or revoking a link, which runs in a transaction of its own.
Each call MUST load and check the authority of the bearer again in this transaction, so an earlier check never counts.
A transaction for a bearer MUST begin with this check.

#### Scenario: Repeated reads reload authority
- **WHEN** the same bearer reads twice and its grant is revoked between the calls
- **THEN** the second read is denied

#### Scenario: An operation without the check
- **WHEN** the code of an operation runs a transaction for a bearer that doesn’t begin with the check
- **THEN** it does not compile, or the lint check fails

### Requirement: Current authority inside the transaction
In its transaction, an operation SHALL check the identity and the schema version of the collection, find the grant of the bearer, load its ancestors up to the only root, take the time once, and decide by the [operation policy](../operation-policy/spec.md).
The number of rows that it loads for this MUST be bounded, whatever is stored, and an operation on one article loads no other article.

#### Scenario: An expired ancestor
- **WHEN** the deadline of any ancestor is at or before the time of the operation
- **THEN** the operation is denied

### Requirement: Sealed requests
The authorization SHALL seal the target and the values of the operation in a private request, such as the article, the new title, and the expected revision of an edit, and execution takes them only from there.
A sealed request MUST only be executable in the transaction that checked it, and a read transaction can’t execute writes.
No other component gets the context of a transaction or a way to run a single action outside of it.
A seal doesn’t prove that a request is executed only once.

#### Scenario: Execute exactly the checked request
- **WHEN** a title change is authorized
- **THEN** its execution uses the article, title, and expected revision that were checked

#### Scenario: Forge or move a request
- **WHEN** code outside the authorization constructs a sealed request or uses one from another transaction
- **THEN** it does not compile

### Requirement: Reading articles
Reading an article SHALL return it with its revision, or nothing if the collection does not store it.
A list needs ReadArticles on the whole collection.
The number of articles that a read loads MUST be bounded, whatever the collection stores, except for an export, which loads all of them.
A malformed article fails every read that returns it, and no other.
Beyond its types and text encoding, a result is validated after the transaction has ended, so that this delays no other connection.

#### Scenario: One-article grant requests a list
- **WHEN** a grant with ReadArticles on one article requests a list
- **THEN** the operation is denied

#### Scenario: Malformed article outside the result
- **WHEN** a holder reads one article or a page while an article that the read doesn’t return is malformed
- **THEN** the read succeeds

### Requirement: Limited lists
A sealed request MAY limit a list to a tag, to a text in the title or the first 500 characters of the URL, or to both.
The comparison SHALL ignore case by Unicode’s case folding, but composed and decomposed letters differ, and so do a character and its percent encoding.
Only the first 100 code points of the text count, with whitespace normalized like in a title, and a text that shows nothing or that no title can contain limits nothing.
No character of the tag or the text has a special meaning.

#### Scenario: Search for a title with an umlaut
- **WHEN** a holder searches for `über` and the collection contains the title `Über Straßen`
- **THEN** the list contains this article

#### Scenario: Characters with a meaning in SQL patterns
- **WHEN** a holder searches for `100%` or `[a]*`
- **THEN** the list contains only articles whose title or URL contains this text, whatever its case

### Requirement: Changing an article
An edit of the title, the tags, and the read state SHALL be authorized as a whole before the article and the submitted revision are looked at, so that a denial reveals nothing about either.
A missing article is a conflict, and so is another revision than the submitted one, even if the article would stay the same.
Otherwise, the revision increases by one if the article changes, and nothing is written if it doesn’t.
At the largest revision, a change MUST be rejected as corruption.

#### Scenario: One permission is missing
- **WHEN** a grant with ReadArticles and only one of ChangeTitles and ChangeTags submits a new title and other tags
- **THEN** the operation is denied, and the article keeps its title, tags, and revision

#### Scenario: Out-of-range revision
- **WHEN** an edit submits a revision that storage can’t represent
- **THEN** an authorized one reports a conflict, and any other is denied

#### Scenario: Retrying a completed change
- **WHEN** a request that already changed the article is repeated with its original revision
- **THEN** it reports a conflict and changes nothing

### Requirement: Adding an article
Unless no addition is left, an authorized one SHALL store nothing in a full collection and report that it is full, before the URL is compared with the stored ones.
Below the quota, it inserts an unread article at revision zero with a random identifier, or changes no stored article if one has the same canonical URL.
Without ReadArticles, the result MUST NOT tell which of the two happened, and both write to the file, because a commit without a write is so fast that it reveals a stored URL.

#### Scenario: Add a stored URL without ReadArticles
- **WHEN** a grant with only AddArticles adds a new URL and then a stored one with another title
- **THEN** both results are the same, both additions have written to the file, and the stored article is unchanged

#### Scenario: Two additions for the last free place
- **WHEN** two connections add different URLs to a collection with one free place
- **THEN** one of them succeeds, and the other waits for it and then finds the collection full, or is busy if the first one takes longer than the wait

### Requirement: Importing articles
An authorized import SHALL insert an article for each bookmark whose URL is neither stored nor that of an earlier bookmark, all in one transaction, and return those that it inserted.
If they are more than the free places of the quota, it MUST store nothing and return both numbers.
All values of the bookmarks are read and checked before the operation begins.

#### Scenario: Failure in the middle
- **WHEN** storage fails or the operation is cancelled after it has inserted some of the articles
- **THEN** the collection contains none of them

#### Scenario: Addition during an import
- **WHEN** another connection adds an article while an import waits for the write lock
- **THEN** the import counts this article and doesn’t store its URL again

### Requirement: Previewing an addition
A preview SHALL be authorized like an addition, before the articles are counted, and return what this addition would return now, without writing anything.
It MUST compare the URL with the stored ones only if a place and an addition are left and the grant has ReadArticles, because its time would otherwise reveal a stored URL.
If an addition is left, its time depends on the number of articles, like that of an addition.
It promises nothing, because the addition checks everything again and can fail.

#### Scenario: Preview of a stored URL
- **WHEN** a grant with only AddArticles previews a new URL and then a stored one
- **THEN** both previews run the same statements, and their results are the same

### Requirement: Deleting an article
A deletion SHALL remove the article together with the grants that are scoped to it and their descendants.
It takes no revision, and a deletion that succeeds returns the same result whether or not the article existed.

#### Scenario: Delete without Read
- **WHEN** a grant with only DeleteArticles on an article deletes it
- **THEN** the article and the grants scoped to it, including the presented one, no longer exist after the commit

### Requirement: Listing links
A list of links SHALL check that the grant can inspect links before it loads any, and then select only those below this grant, and the title of an article only if the grant may read it.
The operation policy MUST decide about each link with its whole path, so that a mistake in the selection fails the list instead of revealing another grant.
A link that is malformed or exceeds its parent fails every list that would contain it, and no other.
Like articles, links are validated after the transaction.

#### Scenario: Grant without InspectLinks
- **WHEN** a grant without InspectLinks lists links while a link below it is malformed
- **THEN** the operation is denied and doesn’t report corruption

### Requirement: Revoking a link
A revocation SHALL check that the grant can revoke links before it looks up the selected one, and then delete this link and everything below it.
The operation policy MUST decide about it with its path to the root, loaded in the same transaction, and a malformed path is corruption and changes nothing.
A missing link gives the same result as a revoked one.
So a holder with RevokeLinks can tell it from one that it may not revoke, but only if it already knows the random identifier.

#### Scenario: Revoke a grant that is not below
- **WHEN** a grant revokes itself, one of its ancestors, or a sibling
- **THEN** the operation is denied and nothing changes

#### Scenario: Link with a malformed path
- **WHEN** storage contains a link with a later deadline than its parent, and a grant above both revokes it
- **THEN** the operation reports corruption and changes nothing, while a revocation of the parent succeeds

### Requirement: Deleting the collection
The deletion of the collection SHALL be denied for every grant except the root, and delete every article, tag, grant, and permission, also malformed and orphaned ones.
The identity and the schema version stay, and the operation MUST NOT remove or replace the file.

#### Scenario: Link with every permission
- **WHEN** a grant with every permission below the root deletes the collection
- **THEN** the operation is denied and nothing changes

### Requirement: Ordering with revocation
Authorization and execution SHALL see the same state of the database.
An operation that is ordered before the revocation of its grant or an ancestor, or before the deletion of the collection, may finish, and one whose check follows this commit MUST be denied.

#### Scenario: Operation that waits for a revocation
- **WHEN** an operation of a link waits while the revocation of this link or of an ancestor, or the deletion of the collection, commits
- **THEN** it is denied and changes nothing

#### Scenario: Two competing edits
- **WHEN** two connections change the title of an article at the same revision
- **THEN** one of them succeeds, and the other waits for it and then conflicts, or is busy if the first one takes longer than the wait

### Requirement: Commit and rollback
An operation SHALL report success only after its commit, and a failure, an exception, or a cancellation before then MUST roll back everything, also while the commit waits for another connection.
Exceptions and cancellation propagate afterward.
A cancellation while SQLite writes the commit or before the operation returns, and a fault because the disk fails at the end of the commit, can leave the change stored, and the caller can’t tell.

#### Scenario: Cancellation while the commit waits
- **WHEN** a change is cancelled while its commit waits for another connection that reads the database
- **THEN** nothing has changed, and other connections can use the database again

### Requirement: Short waits for other connections
An operation that another connection blocks SHALL wait for a short, limited time when it starts and again when it commits, before it reports the collection as busy.
It MUST authorize only after the first wait, with the grants, the time, and the articles as they are then.
A grant that expires during the second wait still counts.
Only reads in progress delay a commit, because it keeps other writes and new reads out.
A wait occupies no operating system thread and ends with a cancellation.

#### Scenario: Expiry during the wait
- **WHEN** a grant expires while its title change waits for the write lock
- **THEN** the title change is denied

### Requirement: Durable writes
A write SHALL use SQLite’s DELETE journal mode, synchronize the database, the journal, and their directory, and overwrite deleted content, and it MUST fail if one of these settings is not in effect.
It never converts a database that uses another journal mode.
Durability after a power loss and secure erasure are not verified, and on macOS, `fsync` does not make the drive flush its cache.

#### Scenario: A database with a write-ahead log
- **WHEN** a title change runs on a database in WAL mode
- **THEN** it fails without changing the journal mode or the article

### Requirement: Error categories
An unknown bearer, a missing ancestor, a rejected chain, and a refused operation SHALL be denials.
Malformed or duplicate rows, inconsistent roots, an exhausted revision, and a change that reaches no row mean that the collection is corrupt, a block that outlasts the wait means that it is busy, and every other storage failure that it is unavailable.
No error contains submitted or stored values.

#### Scenario: A duplicate article row
- **WHEN** storage returns two rows for one article identifier
- **THEN** the operation reports corruption

### Requirement: Caller contract
The caller SHALL use the connection for nothing else during the operation, neither close nor keep it, and supply a trusted clock.
After a failure, it has to return to the code that opened the connection, which closes it.
An operation MUST reject a connection with an active transaction and leave this transaction unchanged.
The types do not enforce the rest of this contract.

#### Scenario: A caller-owned transaction
- **WHEN** an operation is called on a connection inside an active transaction
- **THEN** it fails, and the caller’s changes are neither committed nor rolled back

### Requirement: Opening a link
The opening of a one-time link SHALL check the presented grant and replace its hash in one transaction, so that only one of several openings succeeds.
A repetition checks the grant of the new bearer instead, and changes nothing.
The opening MUST change no other grant and no other field than the hash and the state of the one-time link.

#### Scenario: Two openings at once
- **WHEN** two connections open the same link with different values
- **THEN** one of them succeeds, and the other waits for it and is then denied, or is busy if the first one takes longer than the wait

#### Scenario: Opening ordered after a revocation
- **WHEN** an opening waits while the revocation of the link or of an ancestor commits
- **THEN** it is denied, and neither the previous nor the new bearer works

### Requirement: Additions of a limited grant
An authorized addition by a grant without additions left SHALL store nothing and report this, before it looks at the quota or the URL.
Otherwise, an addition that is accepted MUST decrease the number in the same transaction, for a stored URL just as for a new one if the grant lacks ReadArticles, and no other result decreases it.
A preview reports the same, but decreases nothing.

#### Scenario: Full collection
- **WHEN** a grant with one addition left adds an article to a full collection
- **THEN** the collection is reported as full, and one addition is left

#### Scenario: Failed commit
- **WHEN** an addition of a grant with one addition left is rolled back
- **THEN** no article is stored, and one addition is left
