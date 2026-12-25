# page-design Specification

## Purpose
Defines how the pages look, how they work on small screens, with a keyboard, and with assistive technology, and what a browser has to load for them.

## Requirements

### Requirement: One embedded stylesheet
Each page SHALL contain its complete stylesheet and refer to no other resource, so it uses the fonts of the system and no image files.
Without the stylesheet, every article and form MUST remain usable.

#### Scenario: Open a page
- **WHEN** a browser opens any page of the interface
- **THEN** it applies the stylesheet under the content security policy and loads nothing else for the page

#### Scenario: Browser ignores the stylesheet
- **WHEN** a holder adds and edits articles in a browser that applies no stylesheet
- **THEN** every flow completes

### Requirement: Light and dark colors
Pages SHALL follow the color scheme that the holder’s system asks for.
In both schemes, text MUST have a contrast of at least 4.5:1 to its background, and the borders of form fields and the focus indicator at least 3:1.
If the system replaces all colors with a palette of its own, boxes, form fields, and buttons that have a border MUST keep it.

#### Scenario: Dark system
- **WHEN** a holder whose system prefers dark colors opens a page
- **THEN** the page shows light text on a dark background

#### Scenario: Forced colors
- **WHEN** a holder whose system forces a high-contrast palette opens a list of unread articles
- **THEN** the page uses this palette, and the box of each article has a complete border

### Requirement: Small screens
Pages SHALL need no horizontal scrolling at a width of 320 CSS pixels, also with the longest title, URL, and tags that an article can have, with the longest searched text, and with text enlarged to 200%.
Links and controls MUST measure at least 24 by 24 CSS pixels.
A title or a tag that the browser can’t break into lines, or that its font draws outside of its lines, MUST NOT widen the page or cover another entry of a list; the page cuts it off instead, because another person can have chosen it.

#### Scenario: Long title on a phone
- **WHEN** a holder opens a page with a title of 500 characters without a space on a screen that is 320 CSS pixels wide
- **THEN** the title wraps, and nothing extends beyond the screen

#### Scenario: Ten tags on a phone
- **WHEN** a holder opens a list that contains an article with ten ordinary tags on a screen that is 320 CSS pixels wide
- **THEN** the tags wrap onto several lines, and all of them are visible

#### Scenario: Title with stacked accents
- **WHEN** a holder opens a list that contains an article whose title has many accents on one letter
- **THEN** the article above it looks the same as without this title

#### Scenario: Enlarged text on a phone
- **WHEN** a reader whose browser shows text at twice its size opens the second of three pages on a screen that is 320 CSS pixels wide
- **THEN** the links to both other pages and the page number are visible without horizontal scrolling

### Requirement: Keyboard use
Every link and control SHALL be reachable and usable with a keyboard, in the order in which the page shows them, and show when it has the focus.
The Tab key MUST NOT stop at anything else, such as the hidden fields of a form.

#### Scenario: Edit a title without a pointer
- **WHEN** a holder moves through the page with the Tab key, unfolds the forms of an article, and changes its title
- **THEN** the focus is visible at every step, and the title changes

### Requirement: Structure for assistive technology
Each page SHALL declare its language, name its content in its title and in one first-level heading, and give every form field a label.
The title of a page with a list MUST name this list, what limits it, and, if it has several pages, the number of this one.
Each listed article SHALL have its own heading, and a control that the page repeats for every article MUST refer to the title of its article.
The page MUST state in words what it also shows through color or shape, such as the read state.
The language of a stored title or tag and of a searched text is unknown, so the page MUST declare it as unknown instead of as its own, except in the title of the page, which has only one language.

#### Scenario: Find the right button
- **WHEN** a screen reader reaches the button that marks an article as read
- **THEN** it can announce the title of this article together with the button

#### Scenario: Next page of a list
- **WHEN** a reader follows the link from the first to the second page of all articles
- **THEN** the title of the new page says that it is the second page of all articles

#### Scenario: Read state without colors
- **WHEN** a holder opens a list of read and unread articles without its stylesheet
- **THEN** the text of each article says whether it is read

#### Scenario: List of a search
- **WHEN** a reader searches for a text among the articles with a tag
- **THEN** the title of the new page names the list, the text, and the tag

### Requirement: Problems announced with the page
When a submission is answered with the holder’s page or the page that deletes the collection, and with a message about a problem, the title of the page SHALL begin by saying that nothing was saved or, for this deletion, that nothing was deleted, and a message about a field MUST be connected with it.
A receipt has no such title, also when an add-only holder submits a URL that the collection already contains.

#### Scenario: Invalid URL
- **WHEN** a holder submits an addition with an invalid URL
- **THEN** the page title says first that nothing was saved, and the URL field is marked as invalid and refers to the message

#### Scenario: Missing confirmation
- **WHEN** the owner submits the deletion of the collection without its confirmation
- **THEN** the page title says first that nothing was deleted, and the checkbox is marked as invalid and refers to the message
