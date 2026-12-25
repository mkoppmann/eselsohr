## ADDED Requirements

### Requirement: Preview of an addition
The Store SHALL tell application code what an addition of a URL would return at this moment, without adding or changing anything.
This requires the same permission as the addition, and the result reveals no more than that of the addition.
It takes no title, and promises nothing about a later addition, which checks everything again and can also fail because it has to write.

#### Scenario: Preview before an addition
- **WHEN** application code previews an addition and then adds the same URL, while nobody changes the collection or its grants and the addition doesn’t end with a fault
- **THEN** both results are the same

#### Scenario: Add-only holder previews a stored URL
- **WHEN** application code previews the addition of a URL that the collection already stores through a bearer without ReadArticles
- **THEN** it receives the same result as for a new URL

#### Scenario: Holder who may not add
- **WHEN** application code previews an addition through a bearer without AddArticles on the whole collection
- **THEN** it is denied like the addition

## MODIFIED Requirements

### Requirement: Separate read and write interfaces
Describing the bound grant, reading articles, writing articles, issuing links, listing links, revoking links, and deleting the collection SHALL be separate capabilities, which a function can use only if its caller passes them.
The first two are the read capabilities; listing links is not one of them, since most code that shows articles has no use for it.
Previewing an addition belongs to writing articles, although it changes nothing, because only code that adds articles needs it.
Code that receives only the read capabilities MUST NOT be able to call a write operation, to issue, list, or revoke links, or to delete the collection, whatever the bound bearer permits.
Type checking enforces this for cooperating code; the test suite checks that a read-only function compiles, but not that a writing one is rejected.

#### Scenario: Read-only composition
- **WHEN** an application function receives only the read capabilities
- **THEN** it compiles only if it uses no write operation, neither issues, lists, nor revokes links, and doesn’t delete the collection
