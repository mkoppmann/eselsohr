# The format of the export

Which format should an export of the articles have?
Eselsohr doesn’t read it back, since a backup covers this.

- Bookmarks: the HTML file that browsers exchange, with one folder for unread and one for read articles, because the format has no field for the read state. Tags get the attribute `TAGS`, which Firefox and Pinboard write too.
- JSON: all fields as they are, for scripts, but no other bookmark manager reads it without a conversion.
- None: no export, since a backup is an SQLite file that other programs can read too.

Assumption: bookmarks.
An export is mostly for someone who moves to another program, and browsers and bookmark managers import this file.
How well they keep the two folders hasn’t been tried yet.

Changing it later costs one module and its tests.

Relied on by: slice 3 of [add-offline-maintenance](../changes/add-offline-maintenance/design.md#article-only-export).
