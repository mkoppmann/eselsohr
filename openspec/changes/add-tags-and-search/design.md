# Design

## Context

A collection has two lists, the unread and all articles, and `add-paged-reads` lets SQLite select one page of 50 from them.
The add and edit forms work without JavaScript, and a page of 50 typical articles with all forms has to stay below 100 KB.
Articles are found by paging through the lists, or with the search of the browser within one page.

The bundled SQLite is built without full-text search, and its `lower`, `LIKE`, and `NOCASE` only know the letters of ASCII.

## Goals / Non-Goals

**Goals:**

- One place to edit what describes an article.
- A filter and a search that share their form, their address, and the paged reads.
- A schema that needs no further change for either of them.

**Non-Goals:**

- A language for queries.
- Finding words in another inflection or with a typing error.

## Decisions

### Tags

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Separator in a field | a comma; a space | A comma, so that a tag can consist of several words, and because phones add a space after each word on their own. A tag can’t contain a comma. |
| Case | lower case; as typed | Lower case. Phones capitalize the first letter of a field, and two tags for one topic would have to be merged by hand in each article. The cost is `ios` instead of `iOS`. |
| Other characters | the rules of a title; letters and digits only | The rules of a title, since they already deal with whitespace, control characters, and texts that show nothing, and a tag can be an emoji. |
| Limits | 10 tags of 50 characters for an article; none | The limits, because the quota of articles then also bounds the tags. The length counts after the change to lower case, which can lengthen a text. Only the domain knows the numbers, so another limit needs no new schema. |
| Permission | its own; the one for titles; only links to the whole collection | Its own, ChangeTags, so that someone can order a collection without changing how its articles are called, or the other way around. The cost is a seventh choice in the form for links. Links to one article can have it too, like every other permission to change something. |
| Edit | one form and one operation for title and tags; an own form for tags | One form. Another one for each of 50 articles would add about 25 KB to a page, and two operations would need two revisions for one submission. A holder with only one of the two permissions sees and sends only its field, and an edit leaves what it doesn’t name as it is. The form also sends a field that the holder didn’t touch, so repeating a stale edit can undo another change; its message says that the values below replace what is shown above. |
| Addition | without tags; with them | Without. An add-only holder doesn’t learn whether the collection already stores a URL, and each tag of a new article would be a row that a stored one doesn’t write, so the time of the response would tell. A field that only readers get would need its own rule in the policy. A new article is the first one of the list, with its form for tags. |
| Visibility | everyone who may read the article; only holders of the whole collection | Everyone who may read it, like the read state, which also tells something about the owner. A tag like `gift ideas` can tell the recipient of a link more than intended, so the form for links names the tags. |

A stored tag has to be in the form that validation gives it, like a title.

### Storage of tags

One row for each tag of an article, like `capability_permission` for grants, which SQLite deletes with the article:

```sql
CREATE TABLE article_tag (
    article_id BLOB NOT NULL REFERENCES article(id) ON DELETE CASCADE,
    tag TEXT NOT NULL CHECK (length(tag) > 0 AND instr(tag, ',') = 0),
    PRIMARY KEY (article_id, tag)
) STRICT, WITHOUT ROWID;
CREATE INDEX article_tag_tag ON article_tag(tag);
```

| Alternative | Reason against it |
| --- | --- |
| All tags of an article in one text column | An edit would write one row instead of several, but the list of the tags in use would have to split the texts of all articles in SQL. |
| A JSON array | The same with a function that splits it, but a malformed text would fail the queries for the whole collection. |
| A table of tags with identifiers, and one for the assignment | It saves the repeated text, but a tag without articles would have to be removed, and a rename of a tag, for which it would pay, isn’t planned. |

An index leads from a tag to its articles.
It costs one more write for each tag, and in a trial with 5,000 articles of ten tags, counting the tags in use for every page took 6 ms instead of 22.

A read returns the tags of an article in one column, joined in the same form as in the field and in the order of their code points, which is also that of rendered tags.
A row thus still contains the whole article, and the tags are validated with the rest of it after the transaction.
The joined text would hide a comma inside a stored tag, so the schema rejects it.

The deletion of a collection names this table, like every other one, because rows that refer to no article would survive the deletion of the articles.

### Filter by tag

The view of a list gets an optional tag beside the choice between unread and all articles, so the numbers of both lists and the pages count only articles with this tag.
The listing also contains the tags in use, from the same transaction.
The form shows no numbers beside them, because they would count all articles while the list may show the unread ones.

The page offers them in a `select` element inside a form with GET.
A link for each tag was rejected, because each would repeat the bearer, and phones show a native control that also handles a long list.
The form lists the 200 most used tags, so their number stays bounded, in the order of their code points, since sorting `ö` beside `o` would need a dependency.
The tag that limits the list is always among them, because a form without it would end the filter with the next searched text.

The tag is part of the address like the page number, percent-encoded and validated, and an invalid one counts as none.
Redirects therefore contain values from the request besides the bearer, the tag and the searched text, but only in the form that the server renders.

After a rejected edit, the page shows the article where it is: in the chosen list, otherwise among all articles with the tag, and otherwise among all articles.
An addition returns to the list without limits, since the new article has no tag and may not contain the text.
The listing keeps the number of all articles of the collection beside the numbers within the limits, because the page that deletes the collection, the message about an empty one, and the fold of the add form depend on it.

### Search

The search finds the articles whose title or URL contains the submitted text, and combines with the tag and the read state.

To ignore the case in titles, the table stores each title a second time after Unicode’s case folding, and the search looks for the folded text in it.
“über” then finds “Über”, and “strasse” finds “Straße”.

The address repeats the text in the target of each form, so only its first 100 characters count, and the field takes no more.
Its whitespace is collapsed and trimmed like that of a title, because phones add a space after a word and no stored title has two of them in a row.

| Alternative | Reason against it |
| --- | --- |
| A `GLOB` pattern with both cases of each letter, such as `*[üÜ]b*` | It needs no column, but its time grows with the length of the pattern times that of the texts. A crafted pattern took more than nine seconds for 5,000 long URLs, and a read of this length keeps every write out. |
| A function in Haskell that SQLite calls for each row | It folds every title again for each query and calls back into Haskell from SQLite’s code. |
| Loading all titles and comparing them in Haskell | `add-paged-reads` ended this, because it delays other connections. |
| `LIKE` alone | It doesn’t find “Über”. |

The column is only written, together with the title, and compared; a page never shows it.
It costs about as much space as the titles.

A canonical URL is ASCII, so `lower` is enough for it, and only its first 500 characters are searched, so that the longest URLs don’t take the most time.
The folded text is compared with it too, so “Straße” finds an address with `strasse`, but “über” none with its percent-encoded form.
A page evaluates this condition for the numbers, for its articles, and to find a named article, so up to three times for each article in one transaction, which keeps every commit out.
A temporary table with the matching articles would save two of them, but isn’t worth its complexity: in a trial with 5,000 articles of ordinary length, a search made a page about one millisecond slower.
The slowest collection of this trial had 5,000 titles of 500 and URLs of 8,100 characters, which nearly matched a text of 100 characters at every place.
A rejected edit took 134 ms there in the list of all articles and 248 ms in that of a search, and every addition beside four clients with such a search succeeded.

## Risks / Trade-offs

- [A holder with ChangeTags fills the collection with useless tags] → The limits bound them, and the owner can revoke the link, but not restore the old tags. The same is true for ChangeTitles.
- [Composed and decomposed letters look alike but differ, so a tag can exist twice, and `über` doesn’t find a decomposed title] → Accepted. Keyboards and nearly all web pages produce composed letters, and normalizing them would need another dependency. The folded title is derived from the title, so a later version can compute it in another way without losing anything.
- [The lower case of a letter ignores its place in the word, so `ΟΔΟΣ` becomes `οδοσ` and not `οδος`] → Accepted, because it needs a tag in capital letters that ends with a sigma.
- [A later version of Unicode gives a character in a stored tag another lower case] → Every page with this article would fail until the tag is corrected in the file. Accepted, because this concerns characters that were unknown when the tag was stored. Case folding, which Unicode keeps stable, would turn `straße` into `strasse`.
- [Tags and searched texts stand in addresses] → They reach the history of the browser, like the bearer. The proxy of `add-native-deployment` keeps queries out of its logs.
- [Someone shares an article and doesn’t think of its tags] → The form for links names them. This can’t be taken back, but hiding tags later costs only a condition in the policy and in the pages.
- [The longest tag and text, in emoji, stand in up to 150 addresses of a page and make it several times larger] → Accepted; the limit of 100 KB applies to a list without a limit. An ordinary tag or a short text adds about 3 KB, so such a page has to stay below 104 KB with one of them and below 108 KB with both.
- [More than 200 tags in use hide the rarest from the form] → Accepted until someone has as many. The address still accepts each of them.
- [The folded title and the title disagree] → Every statement that writes one writes both, and a test compares them. A mistake would hide an article from the search, and from nothing else.
- [The tag field makes every page larger] → The limit of 100 KB stays, so the task before it saves as much elsewhere, for example `noopener` beside `noreferrer`, which implies it.

## Open Questions

- Whether a search looks for the submitted text as a whole or for each of its words. It starts with the whole text, which needs one parameter.
