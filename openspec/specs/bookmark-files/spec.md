# bookmark-files Specification

## Purpose
How the holders of links move articles in and out of a collection with the bookmark files of browsers and other programs.
The [protected-operations spec](../protected-operations/spec.md) defines how an import is stored.

## Requirements

### Requirement: Export of all articles
A holder with ReadArticles on the whole collection SHALL be able to export all of its articles as a file that browsers and bookmark managers can import.
It contains the title, the URL, the tags, the read state, and the time of the addition in whole seconds of each article, unread and read ones in two folders and the newest first.
It MUST NOT contain anything about links, or the identifiers of the collection and its articles.
Not every program keeps the folders and the tags.

#### Scenario: Reader of the collection
- **WHEN** a holder with only ReadArticles on the whole collection opens the address of the export
- **THEN** the browser saves a file with every article, whatever the list on the page shows

#### Scenario: Holder who can’t read the collection
- **WHEN** a holder with a link to one article, or without ReadArticles, opens the address of the export
- **THEN** it receives its own page

### Requirement: Complete exports
An export SHALL contain the articles in the state between two transactions.
If one of them is malformed, the holder MUST get an error instead of a file, so that no article is missing without a message.
The browser can tell a file that was cut off from a complete one.

#### Scenario: Malformed article
- **WHEN** one of the stored articles can’t be decoded
- **THEN** the response is 500 and contains no article

### Requirement: Texts in an export
The texts of an article MUST NOT add another bookmark, a folder, or other markup to an export.
A browser MUST save the file instead of showing it.

#### Scenario: Text that looks like markup
- **WHEN** the title of an article contains HTML that ends its bookmark and begins another one
- **THEN** the export contains one bookmark for this article, whose title is this text

### Requirement: Permissions for an import
Importing bookmarks SHALL need ReadArticles, AddArticles, ChangeTags, and ChangeReadState on the whole collection, because it stores tags and read states and tells which URLs are stored.
A link whose additions are limited MUST NOT import, even if some are left.
A holder without these permissions finds no form, and its submission receives the invalid-link response, whatever the file contains.

#### Scenario: Link for a device
- **WHEN** a holder with a link for a device imports a file
- **THEN** the collection contains its bookmarks

#### Scenario: Add-only link
- **WHEN** a holder with only AddArticles submits a file
- **THEN** it receives the invalid-link response, and the collection is unchanged

### Requirement: Import of bookmarks
An import SHALL add the bookmarks of an HTML file that a browser, a bookmark manager, or Eselsohr has written.
An article gets the title, the URL, the tags, the read state, and the time of its bookmark, as far as the file contains them.
Importing an export into a new collection gives the same articles, except for their identifiers, their revisions, and the fractions of a second.
An import never creates or changes a link.

#### Scenario: Export and import
- **WHEN** a holder imports the export of a collection into a new one
- **THEN** the export of the new collection is equal to the first one

#### Scenario: File of a browser
- **WHEN** a holder imports a file whose bookmarks have only a title and a URL
- **THEN** the collection contains them as unread articles without tags, in the order of the file

### Requirement: Values of imported articles
An import SHALL apply the rules for submitted URLs, titles, and tags to the values of the file.
It leaves out a bookmark without a valid URL, each invalid tag, and those after the tenth.
An article gets the beginning of a title that is too long, and its URL if there is no valid one.
One whose time is missing, malformed, not after 1970, or in the future gets the time of the import.
Folders, descriptions, and everything else in the file are ignored, and the page with the form says so.

#### Scenario: Bookmark of a browser page
- **WHEN** a file contains a bookmark for `about:config` between two for websites
- **THEN** the import adds the two and names the other with its line

#### Scenario: Time in the future
- **WHEN** the time of a bookmark is after the import
- **THEN** its article doesn’t stay above those that are added later

### Requirement: Stored articles and the quota
An import MUST NOT change a stored article, also if the file contains its URL with another title.
If a URL stands in the file several times, only the first bookmark counts.
So a repeated import only adds articles that were deleted in between.
An import that would exceed the quota SHALL add nothing and name the number of free places.

#### Scenario: Repeated import
- **WHEN** a holder imports the same file twice, and another one edits an article in between
- **THEN** the second import adds nothing, and the article stays as edited

#### Scenario: Too many bookmarks
- **WHEN** a file contains one new URL more than the collection has free places
- **THEN** the response is 409, and the collection stays unchanged

### Requirement: Size of an import
The server SHALL accept a file of up to 16 MB with at most 20,000 bookmarks, in time that grows in proportion to its size.
It MUST NOT read a file before it has checked that the link permits an import, and gives the file 60 seconds to arrive.
It reads and checks the whole file before the collection has to wait for it.

#### Scenario: Large file without a link
- **WHEN** a client declares a file of 16 MB for an invalid link, and sends only its beginning
- **THEN** it receives the invalid-link response without sending the rest

#### Scenario: Wrong file
- **WHEN** a holder submits a file that doesn’t begin with the name of the format, such as a picture or the saved page of a website
- **THEN** the page of the 422 response says so, and nothing changes, because nobody can undo an import

#### Scenario: Missing quote
- **WHEN** the quote after the URL of a bookmark is missing, and each bookmark has a line of its own
- **THEN** the import adds the others and names this line

### Requirement: Limited transfers
The server SHALL run at most two imports and exports at the same time, and one for each collection, until their responses are sent, because each can need a lot of memory.
Another one waits for a limited time, and then receives the response of a busy collection.
Pages and other forms MUST NOT wait for them, except for the short transaction in which an import or an export uses their collection.

#### Scenario: Slow import
- **WHEN** a holder slowly sends a file, and another one opens its page of the same collection
- **THEN** the second one receives its page at once

#### Scenario: Two files for one collection
- **WHEN** a holder sends a second file while the first one still arrives
- **THEN** the second one waits, and is refused as busy if the first one takes too long

### Requirement: Report of an import
The response to an import SHALL say how many articles it added, and how many bookmarks it left out because their URL was stored or stood earlier in the file.
It MUST also say how many it left out for another reason, and how many of the added articles lost their title or tags, each with the first 50 of them.
These are named by their line, and by their title and address, as far as a page can show them.
None of this is an error, and the response is a page and no redirect.

#### Scenario: Title that is too long
- **WHEN** a title in the file has more characters than an article allows
- **THEN** the article has the beginning of this title, and the report names it with the line

#### Scenario: Website among other bookmarks
- **WHEN** a file contains a hundred bookmarks for pages of the browser itself, and then one for `http://nas:5000/`
- **THEN** the report names this address, because the bookmarks that don’t lead to a website are listed apart

#### Scenario: Reloaded report
- **WHEN** a holder opens the address of the report again without sending the file
- **THEN** it receives the page with the form, and nothing changes
