## MODIFIED Requirements

### Requirement: Separate read and write interfaces
Describing the bound grant, reading articles, writing them, importing bookmarks, issuing links, offering an opening, opening the bound link, listing links, revoking them, and deleting the collection SHALL be separate capabilities, and a function can use only those that its caller passes.
Code with only the first two MUST NOT be able to change anything or to list links, whatever the bearer permits.
Previewing an addition belongs to writing.
The compiler enforces this for cooperating code.

#### Scenario: Read-only composition
- **WHEN** an application function receives only the capabilities to describe the grant and to read articles
- **THEN** it compiles only if it uses no other operation
