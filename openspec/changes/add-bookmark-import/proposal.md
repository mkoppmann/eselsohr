# Proposal

## Why

Only the operator can export the articles of a collection, with the command `export`, and nobody can import a bookmark file.
So the operator has to handle the private bookmarks of everyone who uses the server, and whoever comes from another program has to add each article by hand.

## What Changes

- Whoever can read a collection can export its articles as a bookmark file.
- Whoever has the permissions for everything that an import stores can import such a file on a page of its own, whether it comes from a browser, a bookmark manager, or another collection.
- An import keeps the titles, URLs, tags, read states, and times that the file contains. It adds everything it can or nothing, changes no stored article, and tells which bookmarks it left out.
- The server and the documented reverse proxies accept a larger request for this one form, without keeping the file on a disk or reading it for somebody who isn’t allowed to import it.
- **BREAKING**: The command `export` and `eselsohr-export` of the NixOS module are gone. The operator still backs up and restores collections.

## Capabilities

### New Capabilities

- `bookmark-files`: who can import and export bookmark files, what an import stores and reports, and how many of these larger transfers run at once.

### Modified Capabilities

- `article-management`: the quota also limits an import.
- `application-store`, `operation-policy`, `protected-operations`: reading all articles, and importing several at once.
- `collection-deletion`: the page that deletes a collection offers the export first.
- `web-interface`: the page with the form, and a report that is no redirect.
- `deployment`: the larger request in the reverse proxies.
- `collection-maintenance`: no export by the operator.
- `security-boundaries`: a bookmark file is untrusted.

## Non-goals

- A command for the operator that imports or exports a file.
- Folders, descriptions, and icons of bookmarks.
- Fetching the titles that are missing in a file.
- Other formats, such as JSON or CSV.
- Changing stored articles, for example adding the tags of the file to them.

## Dependencies and approval gates

This change depends on no other one, and changes neither the schema nor the dependencies.

## Impact

- A reader of bookmark files in the domain, two operations of the Store, two routes, and a page.
- The configurations of nginx and Caddy, the NixOS module, and their tests.
- The commands of the operator and of the NixOS module, and the test of the container.
- The guide for operators, and the documents on the architecture and the security model.
