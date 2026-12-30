## MODIFIED Requirements

### Requirement: Page that deletes the collection
The page of the owner SHALL link to a page with the deletion form, which says how many articles are deleted permanently, because this helps to recognize the collection, that every link to the collection stops working, and that backups can still contain it.
Unless the collection is empty, it links to the export of its articles.
At this address, any other holder receives its own page, which has no link to the form.

#### Scenario: Collection without a name
- **WHEN** the owner of a collection with 12 articles opens the deletion form
- **THEN** the form says that the collection contains 12 articles

#### Scenario: Articles to keep
- **WHEN** the owner of a collection with articles opens the deletion form
- **THEN** the page offers the file with all of them
