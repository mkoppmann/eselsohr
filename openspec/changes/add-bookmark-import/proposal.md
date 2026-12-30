# Proposal

## Why

`export` writes the articles of a collection to a file for browsers and bookmark managers, but Eselsohr reads no such file.
So whoever comes from another program, or wants to move articles between collections, has to add each one by hand.

## What Changes

- The operator can import a bookmark file into a collection, also while Eselsohr runs.
- An import keeps the titles, URLs, tags, read states, and times that the file contains, so an export can be imported again.
- It adds everything it can or nothing, changes no stored article, and tells which bookmarks it left out.
- NixOS gets a command for it, and the guide for operators a section.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `collection-maintenance`: the import, and its command for a deployed application.
- `article-management`: the quota also limits an import.
- `security-boundaries`: a bookmark file is untrusted.

## Non-goals

- A form for the holder of a link.
- Folders, descriptions, and icons of bookmarks.
- Fetching the titles that are missing in a file.
- Other formats, such as JSON or CSV.
- Changing stored articles, for example adding the tags of the file to them.

## Dependencies and approval gates

This change depends on no other one, and changes neither the schema nor the dependencies.
The decision [bookmark-import](../../decisions/bookmark-import.md) is open, and the change assumes that only the operator imports.

## Impact

- A reader of bookmark files in the domain, an operation of the storage without a link, and the command `import`.
- The NixOS module, the tests of the module and the container, and the documents for operators, on the architecture, and on the security model.
