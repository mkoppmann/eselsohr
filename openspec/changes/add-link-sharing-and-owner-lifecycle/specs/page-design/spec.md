## MODIFIED Requirements

### Requirement: Small screens
Pages SHALL need no horizontal scrolling at a width of 320 CSS pixels, also with the longest title and URL that an article can have and with text enlarged to 200%.
Links and controls MUST measure at least 24 by 24 CSS pixels.
A title that the browser can’t break into lines, or that its font draws outside of its lines, MUST NOT widen the page or cover another entry of a list; the page cuts it off instead, because another person can have chosen it.

#### Scenario: Long title on a phone
- **WHEN** a holder opens a page with a title of 500 characters without a space on a screen that is 320 CSS pixels wide
- **THEN** the title wraps, and nothing extends beyond the screen

#### Scenario: Title with stacked accents
- **WHEN** a holder opens a list that contains an article whose title has many accents on one letter
- **THEN** the article above it looks the same as without this title

#### Scenario: Enlarged text on a phone
- **WHEN** a reader whose browser shows text at twice its size opens the second of three pages on a screen that is 320 CSS pixels wide
- **THEN** the links to both other pages and the page number are visible without horizontal scrolling

### Requirement: Problems announced with the page
When a submission is answered with the holder’s page or the page that deletes the collection, and with a message about a problem, the title of the page SHALL begin by saying that nothing was saved or, for this deletion, that nothing was deleted, and a message about a field MUST be connected with it.
A receipt has no such title, also when an add-only holder submits a URL that the collection already contains.

#### Scenario: Invalid URL
- **WHEN** a holder submits an addition with an invalid URL
- **THEN** the page title says first that nothing was saved, and the URL field is marked as invalid and refers to the message

#### Scenario: Missing confirmation
- **WHEN** the owner submits the deletion of the collection without its confirmation
- **THEN** the page title says first that nothing was deleted, and the checkbox is marked as invalid and refers to the message
