# collection-storage Specification

## Purpose
How each collection is stored in its own SQLite database, and what is checked before its contents are trusted.

## Requirements

### Requirement: One database per collection
Each collection SHALL be stored in an SQLite file of its own, which is named after the collection identifier and lies in the collections directory.
The presented bearer names the file, so there is no central index.
Separate files limit some mistakes, but they are not operating-system isolation.

#### Scenario: Two collections with repeated identifiers
- **WHEN** two collection files contain articles and grants with the same identifiers
- **THEN** operating on one collection never reads or changes the other file

### Requirement: Existing-only opening
Opening a collection SHALL only open an existing regular file and MUST NOT create a file or directory.
A missing file is told apart from one that can’t be opened, and errors contain no paths or stored values.
A successful opening does not promise that a write will succeed.

#### Scenario: A symbolic link
- **WHEN** the file name of a collection is a symbolic link to a valid database
- **THEN** opening fails

### Requirement: Stored identity and schema version
Opening SHALL require that the file stores the identity of the requested collection and the supported schema version.
It MUST NOT initialize, migrate, or otherwise change a file, except where SQLite itself undoes an interrupted transaction or moves a write-ahead log into it.

#### Scenario: A file belonging to another collection
- **WHEN** the file’s stored identity differs from the requested collection
- **THEN** opening fails, and nothing else in the file is used

### Requirement: Connections end with their use
A connection SHALL be closed after success, failure, exceptions, and cancellation, and the caller receives exceptions and cancellation unchanged.
If another connection blocks the database, opening waits for a short, limited time and then reports it as busy.

#### Scenario: An exception while the database is open
- **WHEN** code that uses an open collection throws an exception
- **THEN** the connection is closed, its unfinished changes are rolled back, and the same exception propagates

### Requirement: Atomic schema initialization
Initialization SHALL install the schema, the collection identity, and the schema version in one transaction, and only into an empty database.
Any failure leaves the database as it was.
Initialization creates no grant and no article, and so no authority.

#### Scenario: Commit fails
- **WHEN** the disk is full or the commit reports contention during initialization
- **THEN** nothing is stored, and a retry succeeds after the cause is removed

### Requirement: Storage constraints
The schema SHALL enforce the length of identifiers and hashes, the names of states and permissions, the depth limit, a deadline for every grant but the root, at most one root, and one article per stored URL.
It deletes the descendants of a deleted grant, and with an article its tags and the grants scoped to it.
It MUST NOT be relied on for canonical values, the number of tags, the permissions or existence of a root, cycles, attenuation, or deadlines, which decoding and the grant checks validate.

#### Scenario: A second root
- **WHEN** trusted SQL inserts a second grant without a parent
- **THEN** the database rejects it

### Requirement: Stored rows are validated
Rows SHALL only decode to values that validation accepts, and are never normalized.
They have no text representation, and errors contain no stored values.
Decoding accepts expired grants, so that they can be managed, and proves neither their ancestry nor possession of their bearers.
Beyond its text encoding, the petname of a grant, which is the name of its link, is only validated when links are listed.

#### Scenario: A noncanonical stored title
- **WHEN** a stored title has surrounding whitespace
- **THEN** decoding fails instead of normalizing it

#### Scenario: A root missing a permission row
- **WHEN** one permission row of a stored root grant is missing
- **THEN** decoding fails

### Requirement: Exact numbers
A revision SHALL be stored beside its article as a nonnegative signed 64-bit number that starts at zero.
Timestamps are stored in Unix microseconds.
An operation cuts the time of its clock to whole microseconds before it stores it, and encoding MUST reject any other time that it can’t represent exactly, instead of rounding it.

#### Scenario: Submicrosecond time
- **WHEN** a time with nanosecond precision is encoded
- **THEN** encoding fails

### Requirement: Tags stored with their article
The schema SHALL store each tag of an article once and reject a tag with a comma, which separates tags when an article is read.

#### Scenario: A stored tag with a comma
- **WHEN** a statement writes the tag `haskell, security`
- **THEN** the database rejects it, so it can’t be read as two tags

### Requirement: Folded titles
Beside each title, the same title after Unicode’s case folding SHALL be stored, so that a search can ignore the case of letters outside of ASCII.
Every operation that writes a title MUST write both.
Reading an article doesn’t compare them, because a wrong folded title only changes what a search finds.

#### Scenario: Title with an umlaut
- **WHEN** an article is stored with the title `Über Straßen`
- **THEN** the folded title is `über strassen`, and reading the article returns `Über Straßen`

### Requirement: SQLite of the system
The application SHALL link the shared SQLite library of the system, so that updates of the system also fix its weaknesses.
With a version before 3.44, the server and every command MUST stop at the start and name the version that they need.
A file with a virtual table, such as one for full-text search, MUST NOT be opened, even if the library supports it.
The text of every SQL statement is fixed in the source, and values only reach SQLite as parameters.

#### Scenario: A table for full-text search
- **WHEN** the file of a collection contains a virtual table of the module `fts5`
- **THEN** opening it fails before anything reads a table

#### Scenario: An old library
- **WHEN** the system contains SQLite 3.40, and somebody starts the server
- **THEN** it stops before it opens a collection, with a message that names SQLite 3.44

### Requirement: Constraints for one-time and limited grants
The schema SHALL reject an unknown state of a one-time grant, a negative number of additions, and a root that is one-time or has a number of additions.
It MUST NOT be relied on for the upper limit of additions, or to reject a number for a grant without AddArticles, which decoding validates.

#### Scenario: Limited root
- **WHEN** trusted SQL sets a number of additions for the root grant
- **THEN** the database rejects it
