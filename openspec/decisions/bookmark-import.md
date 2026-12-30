# Import of bookmarks by the operator

Should only the operator be able to import bookmarks, with a command like `export`?

- Yes: `eselsohr import COLLECTION` reads the file from standard input.
- No: the page of a link that can add, tag, and mark articles also gets a form for the file.

Assumption: yes.
The export is a command too, and a form would need a parser for uploads and larger requests, which the server and the reverse proxies limit to 160 KiB.
In return, an owner who isn’t the operator has to ask for an import.

Changing it later costs the form, the check of its permissions, and the limits, while reading the file stays the same.

Relied on by: [add-bookmark-import](../changes/add-bookmark-import/design.md).
