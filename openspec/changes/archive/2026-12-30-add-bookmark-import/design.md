# Design

## Context

The command `export` writes HTML in the format in which browsers exchange bookmarks.
This format has no specification, and each program adds attributes of its own:

| Program | Time | Tags | Read state |
| --- | --- | --- | --- |
| Eselsohr, linkding | `ADD_DATE` | `TAGS` | `TOREAD` |
| Firefox | `ADD_DATE` | `TAGS` | none |
| Chromium | `ADD_DATE`, or `0` if unknown | none | none |

Browsers also export bookmarks without a web address, such as `javascript:` or `about:`, and the icon of each page, which takes most of the file.

Whoever wrote the file chose its texts, and other people chose the titles of the pages in it, so nobody can vouch for them.

A form of Eselsohr has at most 160 KiB, which is enough for about 1,000 bookmarks without icons.
The server gives each request ten seconds to arrive, and reads a form before it checks the link, so that every malformed form gets the same answer.

## The way through the pages

Somebody moves from a browser to Eselsohr:

1. They save the bookmarks as a file, which most browsers only offer on a computer, in the menu of the bookmark manager.
2. On the page of their link, they follow “Import bookmarks”, which stands above the list, because its end can be many screens away. The next page says again where a browser exports its bookmarks, and what an import doesn’t keep.
3. They choose the file and press “Import”. If it is the wrong file or has too many bookmarks, the same page says so, and nothing was stored.
4. The report counts the added articles, and names those that were left out or lost something, with their title, address, and line. Some of these can then be added by hand, for example without a user name in the address.

Later, they leave again:

1. “Export bookmarks” stands beside the import, and saves the file without another page.
2. The page that deletes the collection offers the same file, because the articles are gone afterward.

## Goals / Non-Goals

**Goals:**

- Holders move their bookmarks in and out of a collection without the operator.
- An export that is imported into a new collection gives the same articles, except for their identifiers, their revisions, and the fractions of a second.
- Nothing gets lost without a message, and repeating an import adds nothing twice.
- Whoever has no link that permits an import can’t make the server or a reverse proxy keep more than a usual form.
- No file can store what a holder couldn’t, or keep the server busy without a limit.

**Non-Goals:**

- Repairing the HTML like a browser does.
- Noticing that a file is incomplete, because programs end it in different ways. Importing the complete file afterward adds the rest.

## Decisions

### Holders import and export, not the operator

The operator shouldn’t have to handle the private bookmarks of others, so both are on the pages of a link, and the command `export` goes away.
What an operator needs is a backup, which also contains the links, and a new owner link for somebody who has lost it.

| Alternative | Reason against it |
| --- | --- |
| Commands for the operator | The operator would get the files. |
| Only the owner’s link can import | The owner link should stay in a safe place, while a link for a device is for everyday use. |

### Permissions

| Action | Permissions for the whole collection |
| --- | --- |
| Export | ReadArticles |
| Import | ReadArticles, AddArticles, ChangeTags, and ChangeReadState, without a limit of additions |

An export contains what the lists show, and the time in seconds instead of the day.

An import stores tags and read states, so it needs the permissions for them, and its report tells which URLs were stored, so it needs ReadArticles.
Links for a device have all of these.
Everyone else finds no link to the form, gets the usual page at its address, and is denied when submitting it.

| Alternative | Reason against it |
| --- | --- |
| AddArticles is enough, and tags and read states are left out without their permission | The holder would lose them, and without ReadArticles, one file could test thousands of URLs at once. |
| A new permission | Existing links wouldn’t have it, and the form for links would need another choice. |
| Imports with limited additions, each counted | Such a link is for single contributions. This can be added later. |

### Reading the file

Like the search for the title of a page, this is a search for tags and no parser for HTML.
It passes each byte a fixed number of times at most, so it takes time in proportion to the size of the file.

The browsers and bookmark managers begin the file with `<!DOCTYPE NETSCAPE-Bookmark-file-1>`.
A file without this name is refused, because the saved page of a website could otherwise add hundreds of links, which nobody can undo.

- A bookmark is an `A` element with `HREF`, wherever it stands, also in a comment or a description.
- The names of tags and attributes can have any case, and the first of two equal attributes counts.
- An element ends at its end tag, or else at the next bookmark, folder, description, or separator, or at the end of a list.
  Without the end tag, its title is lost, because it can contain a tag that a program didn’t escape.
- A tag is broken if a quoted value contains a line break or is followed by anything but a space, or if another tag begins between its attributes, because then a quote or its end is missing.
  The bookmark is left out, and the search goes on inside of its tag, so that it can’t hide the next one.
- A bookmark that isn’t complete at the end of the file is left out, so that importing the complete file adds it.

Each value is read as UTF-8 and goes through the parser for submitted ones.
One with more than 64 KiB is invalid, because replacing its character references could take a hundred times its size in memory.

| Value | If it is missing or invalid |
| --- | --- |
| URL | The bookmark is left out. |
| Title | The article gets the beginning of a title that is too long, and otherwise its URL as the title, like one whose page has no title. |
| Tags | Each invalid one is left out, and so are those after the tenth. |
| Read state | The article is unread, like a new one. |
| Time | The article gets the time of the import. Zero, with which Chromium says that the time is unknown, is invalid, and so is a time in the future, which would keep the article above all later ones. |

Articles whose times don’t differ keep the order of the file, because some programs export no times.
For this, their times differ by microseconds, which no page and no export shows.

| Alternative | Reason against it |
| --- | --- |
| A library for HTML | It would be a new dependency for two kinds of tags. |
| Refuse a file with an invalid bookmark | Most exports of browsers contain one. |
| Turn folders into tags | Many folders are no topics, such as the one for the toolbar, whose name also depends on the language. An option can add this later. |
| Mark articles without a read state as read | Whoever moves to Eselsohr would find an empty first page. |

### Stored URLs and the quota

A bookmark whose URL is stored or stood earlier in the file adds nothing, and the stored article stays as it is.
So an import can be repeated, for example after an interruption or if it is unknown whether it was stored.
It never undoes an edit, but brings back articles that were deleted since the export.

All articles are added in one transaction, or none of them if they exceed the quota.
The page then names the number of free places.

| Alternative | Reason against it |
| --- | --- |
| Fill the collection up to the quota | The holder would have to find out which articles are missing. |
| Ignore the quota | It keeps the pages fast, and the operator chose it. |

### How long others wait

The file is read and checked before the turn of the import, and an export decodes its articles after its own, so requests to the same collection only wait for the transaction.
With 5,000 typical bookmarks, an import takes a quarter of a second in total, and reading the articles for an export a hundredth.
Other holders wait for their turn and don’t fail.

### The larger request

Only `/b/<bearer>/import` accepts up to 16 MiB, which is enough for 5,000 bookmarks with icons of 3 KB, and everything else still 160 KiB.
The server first checks that the link permits an import and only then reads the body, so a stranger can’t make it keep a file.
Reading may take 60 seconds instead of ten, because the upload of a home connection is slow.

The form sends the file as `multipart/form-data`, the only encoding in which browsers send files.
It has one field, so taking off the first and the last lines of the body is enough, and no parser for several parts is needed.

nginx and Caddy pass the body on while it arrives.
They answer with an error of their own if they can’t send the rest of a rejected file, so the server receives and discards it for up to five seconds after its response.

| Alternative | Reason against it |
| --- | --- |
| The proxy keeps the body in its memory first, as for other forms | It doesn’t know the link, so strangers could fill its memory. |
| The proxy writes it to a temporary file | Private bookmarks would reach the disk. |
| A text area for the content of the file | On a phone, nobody can copy a file into it. |
| A library for the encoding | It would be a new dependency for a few lines. |

### At most two transfers

An import of the largest file needs up to 250 MB of memory, and so does an export of 5,000 articles with the longest URLs.
So the server runs at most two imports and exports at the same time, and one for each collection, until the response is sent.
Others wait for up to five seconds, and then get the page of a busy collection.
Without the limit for each collection, the links of one could keep everyone else from importing.
Pages and other forms never wait for this.
Two people with links to different collections can still occupy both places, for example by reading an export slowly, and then only the imports and exports of others wait.

### The report

The response to an import is a page with the number of articles that it added, the number of bookmarks that it left out because their URL was stored or repeated, how many because they had no valid one, and how many of the added articles lost their title or tags.
It names the first 50 bookmarks that lost something or weren’t usable, with their titles, addresses, and lines, because nobody finds a line in a file with thousands of icons.
Those that don’t lead to a website, such as the pages of the browser itself, are a group of their own, because they would otherwise hide the others.
Unlike other submissions, this gives no redirect, because the address would have to contain the report.
Reloading the page asks the browser to send the file again, which adds nothing.

### The export

The file has only what browsers write themselves, and `TOREAD` for the read state.
It comes from one read transaction, and one malformed article fails it as a whole, so that no article is missing without a message.
The response declares no length, because its text is created while it is sent and doesn’t have to be kept.
A browser still notices an export that was cut off, because the chunked encoding has an end.

## Risks / Trade-offs

- [Somebody imports the wrong bookmark file, and nothing removes hundreds of articles at once] → The page says so before the import.
- [A holder of a link for a device adds articles with a time in the past, which the owner doesn’t notice at the top of the list] → Such a link can also delete and change every article, so it is only for people who are trusted this far.
- [A hostile file with 16 MiB keeps one processor busy for up to 15 seconds] → Only a link with the permissions can send it, only two at a time, and other requests still get their share.
- [A program writes a file in a way that this search misreads, or without the name of the format] → The exit review tries files in the formats of Firefox, Chromium, and linkding.
