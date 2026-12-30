## ADDED Requirements

### Requirement: Import of bookmarks
An operator command SHALL add the bookmarks of an HTML file that a browser, a bookmark manager, or an export has written to one collection, also while the application uses it.
An article gets the title, the URL, the tags, the read state, and the time of its bookmark, as far as the file contains them.
Importing an export into a new collection gives the same articles, except for their identifiers, their revisions, and the fractions of a second.
An import never creates, changes, or needs a link.

#### Scenario: Export and import
- **WHEN** the operator imports an export into a new collection
- **THEN** an export of the new collection is equal to the first one

#### Scenario: File of a browser
- **WHEN** the operator imports a file whose bookmarks have only a title and a URL
- **THEN** the collection contains them as unread articles without tags, in the order of the file

### Requirement: Values of imported articles
An import SHALL apply the rules for submitted URLs, titles, and tags to the values of the file.
It leaves out a bookmark without a valid URL, each invalid tag, and those after the tenth.
An article without a valid title gets its URL as the title.
One whose time is missing, malformed, not after 1970, or in the future gets the time of the import.
Folders, descriptions, and everything else in the file are ignored.

#### Scenario: Bookmark of a browser page
- **WHEN** a file contains a bookmark for `about:config` between two for websites
- **THEN** the import adds the two and names the line of the other

#### Scenario: Time in the future
- **WHEN** the time of a bookmark is after the import
- **THEN** its article doesn’t stay above those that are added later

### Requirement: Stored articles and the quota
An import MUST NOT change a stored article, also if the file contains its URL with another title.
If a URL stands in the file several times, only the first bookmark counts.
So a repeated import only adds articles that were deleted in between.
An import that would exceed the quota SHALL add nothing and name the number of free places.

#### Scenario: Repeated import
- **WHEN** the operator imports the same file twice, and a holder edits an article in between
- **THEN** the second import adds nothing, and the article stays as edited

#### Scenario: Too many bookmarks
- **WHEN** a file contains one new URL more than the collection has free places
- **THEN** the import fails, and the collection stays unchanged

### Requirement: Import in one step
An import SHALL add either all of its articles or none, whatever interrupts it.
If the application blocks the collection, it waits for a limited time and then fails without changes.
It MUST refuse a collection without exactly one root grant, because it was deleted or damaged.
If it is unknown whether the articles were stored, the command MUST fail and say this, and that the import can be repeated.

#### Scenario: Interrupted import
- **WHEN** an import ends before it commits
- **THEN** the collection contains none of its articles

#### Scenario: Deleted collection
- **WHEN** the operator imports a file into a collection that its owner deleted
- **THEN** the command fails and leaves the file of the collection unchanged

### Requirement: Input of an import
An import SHALL read its file from standard input, and refuse a terminal and a closed input.
It MUST read and check the whole file before it opens the collection, so that nobody waits for its input.
It refuses a file with more than 64 MiB, with more than 100,000 bookmarks, or without any, and its time grows in proportion to the size of the file.

#### Scenario: Wrong file
- **WHEN** the operator passes a file without bookmarks, such as a backup
- **THEN** the command fails, says so, and changes nothing

#### Scenario: Missing quote
- **WHEN** the quote after the URL of a bookmark is missing, and each bookmark has a line of its own
- **THEN** the import adds the others and names this line

### Requirement: Report of an import
After an import, the command SHALL print how many articles it added, and how many bookmarks it left out because their URL was stored or stood earlier in the file.
It MUST also say how many it left out for another reason, and how many of the added articles lost their title or tags, each with the first lines of the file where this happened.
None of this is a failure, and no message contains a text of the file, because it could control the terminal.

#### Scenario: Title that is too long
- **WHEN** a title in the file has more characters than an article allows
- **THEN** the article has its URL as the title, and the report names the line

## MODIFIED Requirements

### Requirement: Complete exports
Before its first output, an export SHALL check a copy of the collection like a backup does and validate every article, and fail without output if one of these fails, so that no article is missing without a message.
If its output fails, it MUST end with a failing status, because a program may import an incomplete file without noticing.

#### Scenario: Deleted collection
- **WHEN** the operator exports a collection that its owner deleted
- **THEN** the command fails, says that the collection has no owner link, and writes nothing to standard output

#### Scenario: Malformed article
- **WHEN** one of the stored articles can’t be decoded
- **THEN** the command fails and writes nothing to standard output

### Requirement: Commands of a deployed application
The NixOS module SHALL install commands that back up, restore, and export a collection, import bookmarks, reset the owner, and clean up, which only root can run, with the user and the restrictions of the service.
The container image SHALL allow the same in the running container, or in a second one with its volume if a command needs the lock alone.
Input and output MUST NOT appear in the journal or the container’s log, and a failure MUST give the operator a message and a failing status.

#### Scenario: Backup and export
- **WHEN** the operator backs up or exports a collection while the service or the container runs
- **THEN** the output contains its articles, and the journal or the log of the container contains none of them

#### Scenario: Import
- **WHEN** the operator imports a bookmark file while the service or the container runs
- **THEN** the pages show its articles, and the journal or the log of the container contains none of them

#### Scenario: Reset
- **WHEN** the operator resets the owner of a collection while the service or the container runs
- **THEN** the application denies the previous owner URL, and the journal or the log doesn’t contain the new one

#### Scenario: Restore
- **WHEN** the operator stops the service or the container, restores a backup, and starts the application again
- **THEN** the owner URL shows the articles of the backup, and none that were added afterward

#### Scenario: Restore on a new server
- **WHEN** the operator restores a backup before the application has started there for the first time
- **THEN** the owner URL shows the articles of the backup after the start

#### Scenario: Unprivileged user
- **WHEN** another user of the server runs a command of the module
- **THEN** it fails without output, and every collection is unchanged
