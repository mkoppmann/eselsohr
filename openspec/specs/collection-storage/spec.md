# collection-storage Specification

## Purpose
How each collection is stored in its own SQLite database, and what is checked before its contents are trusted.

## Requirements

### Requirement: One database per collection
Each collection SHALL be stored in its own SQLite file, which is named after the collection identifier and lies in the collections directory.
The presented bearer names the file, so there is no central index.
Separate files limit some storage mistakes, but they are not operating-system isolation.

#### Scenario: Two collections with repeated identifiers
- **WHEN** two collection files contain articles and grants with the same identifiers
- **THEN** operating on one collection never reads or changes the other file

### Requirement: Existing-only opening
Opening a collection SHALL only open an existing regular file and MUST NOT create a file or directory.
A missing file is distinguished from one that can’t be opened, such as a symbolic link, and errors contain no paths or stored values.
A successful opening does not promise that a write will succeed.

#### Scenario: A missing collection file
- **WHEN** opening is requested for a collection whose file does not exist
- **THEN** it reports the file as missing and creates nothing

#### Scenario: A symbolic link
- **WHEN** the file name of a collection is a symbolic link to a valid database
- **THEN** opening fails

### Requirement: Stored identity and schema version
Opening SHALL require that the file stores the identity of the requested collection and the supported schema version.
It MUST NOT initialize, migrate, or otherwise change a file, such as its journal mode, except for SQLite’s own recovery of an interrupted transaction.

#### Scenario: A file belonging to another collection
- **WHEN** the file’s stored identity differs from the requested collection
- **THEN** opening fails, and nothing else in the file is used

#### Scenario: An unsupported schema version
- **WHEN** a file with the matching identity has an older or a newer schema version
- **THEN** opening fails and leaves the file unchanged

### Requirement: Connections end with their use
A connection SHALL be closed after success, failure, exceptions, and cancellation, and the caller receives exceptions and cancellation unchanged.
If another connection blocks the database, opening waits for a short, limited time and then reports it as busy.

#### Scenario: An exception while the database is open
- **WHEN** code that uses an open collection throws an exception
- **THEN** the connection is closed, its unfinished changes are rolled back, and the same exception propagates

#### Scenario: A locked database
- **WHEN** another connection holds a lock that blocks the identity check
- **THEN** opening succeeds if the lock is released during the wait, and otherwise reports the database as busy

### Requirement: Atomic schema initialization
Initialization SHALL install the schema, the collection identity, and the schema version in one transaction, and only into an empty database.
Any failure leaves the database as it was.

#### Scenario: Commit fails
- **WHEN** the disk is full or the commit reports contention during initialization
- **THEN** nothing is stored, and a retry succeeds after the cause is removed

#### Scenario: A nonempty database
- **WHEN** initialization targets a database that already contains objects
- **THEN** it fails without changing the database

#### Scenario: Initialization creates no authority
- **WHEN** initialization succeeds
- **THEN** the database contains no grant and no article

### Requirement: Storage constraints
The schema SHALL enforce the limits of articles and grants that SQLite can express as constraints, allow at most one root grant, and delete the descendants of a deleted grant and the grants scoped to a deleted article.
It MUST NOT be relied on for canonical identifiers, titles, tags, and URLs, the number of tags, the permissions of the root, cycles, attenuation, deadlines, or the existence of a root, which decoding and the grant checks validate.

#### Scenario: A second root
- **WHEN** trusted SQL inserts a second grant without a parent
- **THEN** the database rejects it

### Requirement: Stored rows are validated
Rows SHALL only decode to values that validation accepts, without normalizing them.
They have no text representation, and errors contain no stored values.
A revision is stored beside its article as a nonnegative signed 64-bit number that starts at zero.
Decoding a grant accepts expired ones, so that they can be managed, and establishes neither its ancestry nor possession of its bearer.
A grant may have a petname, which is the name of its link.
Decoding a grant doesn’t validate it, because only listing links reads the stored name, and validates it then.

#### Scenario: A noncanonical stored title
- **WHEN** a stored title has surrounding whitespace
- **THEN** decoding fails instead of normalizing it

#### Scenario: A root missing a permission row
- **WHEN** one permission row of a stored root grant is missing
- **THEN** decoding fails

#### Scenario: A foreign grant
- **WHEN** a grant scoped to another collection is encoded
- **THEN** encoding fails

### Requirement: Exact timestamps
Timestamps SHALL be stored exactly in Unix microseconds, and a time that can’t be represented is rejected instead of rounded.

#### Scenario: Submicrosecond time
- **WHEN** a time with nanosecond precision is encoded
- **THEN** encoding fails

### Requirement: Bundled SQLite engine
The application SHALL link the SQLite engine that is bundled with its dependencies, at least version 3.45.0, so that deployment needs no SQLite library of the system.
It MUST be built without full-text search and the `dbstat` table, and with URI filenames turned off, since Eselsohr uses none of them.
The text of every SQL statement is fixed in the source, and values only reach SQLite as parameters.
SQLite fixes arrive only through an update of the dependency and a rebuild.

#### Scenario: Inspect the linked libraries
- **WHEN** `ldd` on Linux or `otool -L` on macOS inspects the SQLite test executable
- **THEN** it lists no SQLite shared library

#### Scenario: Read the compile options
- **WHEN** the SQLite tests read the compile options of the linked engine
- **THEN** they name no extension and no URI filenames

### Requirement: One article per stored URL
The schema SHALL allow at most one article per stored URL, which is always the canonical rendering.

#### Scenario: A second article with the same URL
- **WHEN** trusted SQL inserts an article with the URL of an existing article
- **THEN** the database rejects it

### Requirement: Tags stored with their article
The schema SHALL store each tag of an article once, reject a tag with a comma, which separates tags when an article is read, and delete the tags with their article.
The deletion of a collection MUST also delete tags that belong to no article.
Decoding an article MUST reject stored tags that are not in the form that validation gives them, or that are too many.

#### Scenario: Delete an article with tags
- **WHEN** an article that has tags is deleted
- **THEN** the database contains none of them for this article, and the tags of other articles are unchanged

#### Scenario: A stored tag with a comma
- **WHEN** a statement writes the tag `haskell, security`
- **THEN** the database rejects it, so it can’t be read as two tags

#### Scenario: A noncanonical stored tag
- **WHEN** a stored tag contains an upper-case letter or surrounding whitespace
- **THEN** decoding its article fails instead of normalizing the tag

### Requirement: Folded titles
Beside each title, the schema SHALL store the same title after Unicode’s case folding, so that a search can ignore the case of letters outside of ASCII.
Every operation that writes a title MUST write both.
Reading an article doesn’t compare them, so a folded title that doesn’t belong to its title only changes what a search finds.

#### Scenario: Title with an umlaut
- **WHEN** an article is stored with the title `Über Straßen`
- **THEN** the folded title is `über strassen`, and reading the article returns `Über Straßen`

#### Scenario: Folded title after an edit
- **WHEN** the title of an article is changed
- **THEN** the folded title is that of the new title
