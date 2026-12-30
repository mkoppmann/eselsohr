## MODIFIED Requirements

### Requirement: One page per bearer
Each bearer URL SHALL lead to one page, which only shows what the permissions and the scope of its grant allow, and MUST offer only the forms that the grant permits.
The forms for links, the list of issued links, the form for an import, and the one that deletes the collection have pages of their own for the holders who can use them.
The server renders every address, so a holder never has to construct one, except to fill the add form.

#### Scenario: Add-only holder
- **WHEN** a holder with only AddArticles on the whole collection and no limit opens its bearer URL
- **THEN** the page shows the add form and no article, count, or other form

### Requirement: Server-generated redirects
After an accepted submission, the server SHALL redirect to an address that it generates, which MUST contain nothing from the request besides the bearer or its replacement and, normalized and percent-encoded, the list, its page and limits, and a revoked link’s identifier, name, and next link.
If a deletion removed the holder’s own grant, it leads to a notice, whose address and text contain nothing from the request.
A new link and an import’s report stay out of addresses and are shown directly.

#### Scenario: Tag with characters that have a meaning in addresses
- **WHEN** a holder edits an article in the list of the tag `c++ & co#1`
- **THEN** the response redirects to the list of this tag, and its address contains no other parameters

### Requirement: Complete and limited request bodies
A body larger than 160 KiB, or than 16 MiB for an import, SHALL be rejected before its fields are decoded, and the first limit admits every title, URL, and list of tags within its own limits.
A form MUST only be processed if as many bytes as declared arrived, and bytes beyond this length are ignored.
Only `&` separates the fields of a form, so a raw semicolon belongs to its value, while an import has to consist of exactly one file.

#### Scenario: Form without a declared length
- **WHEN** a client submits a form with chunked transfer encoding
- **THEN** the response is 411, and nothing changes

#### Scenario: Form cut off before its declared length
- **WHEN** the body of a form ends before the declared length
- **THEN** nothing changes, and the client receives 400 or no response
