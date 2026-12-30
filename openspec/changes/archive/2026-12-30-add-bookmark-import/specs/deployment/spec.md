## MODIFIED Requirements

### Requirement: No temporary files with pages
The documented reverse proxies and those of the NixOS module MUST NOT write a page, a form, or an imported or exported file to a temporary file, because the pages contain bearers and the files private bookmarks.

#### Scenario: Slow browser
- **WHEN** a browser slowly reads a page that is larger than the usual buffers of nginx
- **THEN** nginx writes no temporary file

#### Scenario: Import
- **WHEN** a browser sends a bookmark file that is larger than a usual form
- **THEN** the proxy writes no temporary file

## ADDED Requirements

### Requirement: Larger request for an import
The documented reverse proxies and those of the NixOS module SHALL accept a larger request only at the address for an import, and pass it on while it arrives, because they can’t tell whether the link permits an import.
Everywhere else, they MUST reject a request with more than the largest form.

#### Scenario: Large request at another address
- **WHEN** a client sends 200 KB to the address of the add form
- **THEN** the proxy rejects it

#### Scenario: Large request with an invalid link
- **WHEN** a browser sends a file of 15 MB for an invalid link
- **THEN** it receives the invalid-link response through the proxy before the whole file has arrived
