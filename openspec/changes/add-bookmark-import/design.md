# Design

## Context

`export` writes HTML in the format in which browsers exchange bookmarks.
This format has no specification, and each program adds attributes of its own:

| Program | Time | Tags | Read state |
| --- | --- | --- | --- |
| Eselsohr, linkding | `ADD_DATE` | `TAGS` | `TOREAD` |
| Firefox | `ADD_DATE` | `TAGS` | none |
| Chromium | `ADD_DATE`, or `0` if unknown | none | none |

Browsers also export bookmarks without a web address, such as `javascript:` or `about:`, and the icon of each page, which takes most of the file.

Whoever wrote the file chose its texts, and other people chose the titles of the pages in it, so the operator can’t vouch for them.

## Goals / Non-Goals

**Goals:**

- An export that is imported into a new collection gives the same articles, except for their identifiers, their revisions, and the fractions of a second.
- No bookmark, title, or tag gets lost without a message, and repeating an import adds nothing twice.
- No file can make an import run without a limit or store what a holder couldn’t.

**Non-Goals:**

- Repairing the HTML like a browser does.
- Noticing that a file is incomplete, because programs end it in different ways. Importing the complete file afterward adds the rest.

## Decisions

### A command of the operator

`eselsohr import COLLECTION` reads the file from standard input, as `restore` does with a backup.
Like `restore`, it refuses a terminal and a closed standard input.
Like `reset-owner`, it needs no link, shares the lock of the collections directory with the running application, and refuses a collection without its owner link, because nobody could open the added articles.

| Alternative | Reason against it |
| --- | --- |
| A form on the page of a link | It needs a parser for uploads and larger requests, and its holder could add thousands of articles at once. The decision [bookmark-import](../../decisions/bookmark-import.md) is open. |
| A command that gets a link instead of the identifier | The operator would need a link of the owner, and it would stay in the history of the shell. |

### Reading the file

Like the search for the title of a page, this is a search for tags and no parser for HTML.
It passes each byte a fixed number of times at most, so it takes time in proportion to the size of the file.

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
| Title | The article gets its URL as the title, like one whose page has no title. |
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
The message then names the quota and the number of free places, and the operator can raise the quota or shorten the file.

| Alternative | Reason against it |
| --- | --- |
| Fill the collection up to the quota | The operator would have to find out which articles are missing. |
| Ignore the quota | It keeps the pages fast, and a restore, which ignores it, only brings back what has been there. |
| Several transactions | They would block other writes for shorter times, but an import could stop halfway. Storing 5,000 typical articles takes a tenth of a second, and a request waits for half a second. |

The command reads and checks the whole file before it opens the collection, so a slow input blocks nobody.

### Limits

A file can have at most 64 MiB, which is enough for the icons of some thousand bookmarks, and at most 100,000 bookmarks.
Together with the limits of the values, this bounds the memory of the command and the number of queries in its transaction.

### The report

After an import, the command prints how many articles it added, and ends with a successful status.
It also prints how many bookmarks it left out because their URL was stored or repeated, how many because they had no valid one, and how many of the added articles lost their title or tags.
For the last two, it names the first ten lines.
It never prints a text of the file, which could control the terminal.

If the file contains no bookmark, the command fails, because it probably got the wrong file.

## Risks / Trade-offs

- [The operator imports the wrong file, and nothing removes hundreds of articles at once] → The guide says to back up the collection first.
- [Submissions to the collection wait while the articles are stored, and are refused as busy after half a second] → The exit review measures this with as many articles as the default quota allows. If typical ones take longer, the import needs several transactions.
- [A program writes a file in a way that this search misreads] → The exit review tries exports of Firefox, Chromium, and linkding.
