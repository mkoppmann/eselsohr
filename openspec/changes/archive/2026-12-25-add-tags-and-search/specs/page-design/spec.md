# Spec delta: page-design

## MODIFIED Requirements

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
