# Design

## Context

Before this change, `listArticles` returned all articles of the bound collection, and `Eselsohr.Web.View` filtered, ordered, counted, and cut them.
It also searched this list for the article of a rejected edit, whose page it showed, for the article that already stored a submitted URL, which it named with a link to its place among all articles, and for the neighbor at which a holder continues after an article has left the list.

## Goals / Non-Goals

**Goals:**

- The rows that a page loads and validates are those of its articles, whatever else the collection stores.
- A transaction lasts only as long as its queries.
- Everything on a page still comes from one state of the collection, and the authorization stays in the same transaction.

**Non-Goals:**

- Reads whose time is independent of the size of the collection; counting and ordering still visit every article once.

## Decisions

### Selecting a page

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Where the list is cut | in SQL; in a pure function over the identifiers, states, and times of all articles; in the page function as before | In SQL. The pure function would run inside the transaction and still receive a row for each article. The cost is that the order and the filter are now part of a statement, so their tests need a database. |
| Position | page numbers; “older than this article” | Page numbers, as the pages show them already. |
| Page size | a constant; an argument | A constant of 50 beside the arithmetic of the pages, since the only caller needs no other. |
| Schema | unchanged; an index for the lists | Unchanged. An index that also contains the read state would save sorting the list for each page and reading past the URLs of other articles, which together take about 20 ms for 5,000 articles with URLs of 8,100 characters, but every addition would write more. Revisit this if a quota far above the default becomes common. |

The new pure module `Eselsohr.Listing` holds the view, which consists of a filter and a page number, the arithmetic that turns a position into a page, and the listing.
A listing can be traversed over its articles, so the adapter selects a listing of rows, validates each of them, and converts the result for the Store without another type.

The statement orders by the time of creation, newest first, and then by the identifier.
The bytes of a stored identifier have the same order as its text, so articles of the same time keep their places.
An inner query selects the `rowid` of each article on the page, and the outer one the complete rows, because the database would otherwise also sort the titles and URLs of other articles.
SQLite keeps temporary data in memory, since the pages of a collection far above the default quota would otherwise need a writable directory for the file in which it sorts.

### Interface of the reads

| Read | Scope | Result |
| --- | --- | --- |
| `readArticle` | the article | the article with its revision, or nothing |
| `listArticles` | the whole collection | a listing: one page of a list, the articles beside it, and the sizes of both lists |

The listing also contains the articles before and after the page, because one of them is the neighbor of an article at the edge of the page.
Their identifiers would be enough, but complete rows need no other statement and are checked like the others.

One function with both results would need a type that says which of them the caller gets.

A listing can have a focus, which is an article that matters for the page although the request doesn’t say where it is:

- The article of a rejected edit replaces the page number, and the filter as well if the chosen list doesn’t contain it.
- The article with a submitted URL leaves the page as it is and is returned beside it, with its page in the list of all articles.

A separate read for the focus was rejected, because the collection could change in between.
The adapter counts the articles before the focus and leaves the rest to the pure module.

### Validating the rows

The adapter validates the rows after the transaction has ended, and only those that it returns, because this needs nothing from the database.
SQLite’s types and the encoding of a text are still checked while a row is loaded.
The number of rows is checked in the transaction: it has to be the one that the sizes promise, and a focus must not be stored twice.
A limit on the outer statement keeps the number small even if the table is damaged.

A malformed article fails the pages that contain it or lie beside it, and the operator receives the message about a corrupt collection when someone opens one of them.
Until then, nobody notices if a malformed URL has been added again in its valid form.

## Risks / Trade-offs

- [A malformed article on the first page of the unread list still hides the links to the other pages] → Accepted, since until now it failed every page, and only damage or another program can store one.
- [The order in SQL differs from the one that a test expects] → A property compares the pages of generated collections with a filter and a sort in Haskell.
- [A position is outdated when the holder follows its link] → As before, since the list can change at any time.
