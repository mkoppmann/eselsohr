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
