# page-design Specification

## Purpose
How the pages look, what a browser loads for them, and how they work on small screens, with a keyboard, and with assistive technology.

## Requirements

### Requirement: One embedded stylesheet
Each page SHALL contain its complete stylesheet and load nothing else, so it uses the fonts of the system and no image files.
Without the stylesheet, every article and form MUST remain usable.

#### Scenario: Open a page
- **WHEN** a browser opens any page of the interface
- **THEN** it applies the stylesheet under the content security policy and loads nothing else for the page

### Requirement: Light and dark colors
Pages SHALL follow the color scheme that the holder’s system asks for.
In both schemes, text MUST have a contrast of at least 4.5:1 to its background, and the borders of form fields and the focus indicator at least 3:1.
If the system replaces all colors with its own palette, every box, form field, and button that has a border MUST keep it.

#### Scenario: Forced colors
- **WHEN** a holder whose system forces a high-contrast palette opens a list of unread articles
- **THEN** the page uses this palette, and the box of each article has a complete border

### Requirement: Small screens
Pages SHALL need no horizontal scrolling at a width of 320 CSS pixels, also with the longest title, URL, tags, name of a link, and searched text, and with text enlarged to 200%.
Links and controls MUST measure at least 24 by 24 CSS pixels.
A title, a tag, or the name of a link that the browser can’t break into lines, or that its font draws outside of them, MUST NOT widen the page or cover other text.
The page cuts it off instead, but leaves room for ordinary accents.

#### Scenario: Long title on a phone
- **WHEN** a holder opens a page with a title of 500 characters without a space on a screen that is 320 CSS pixels wide
- **THEN** the title wraps, and nothing extends beyond the screen

#### Scenario: Ten tags on a phone
- **WHEN** a holder opens a list that contains an article with ten ordinary tags on a screen that is 320 CSS pixels wide
- **THEN** the tags wrap onto several lines, and all of them are visible

#### Scenario: Title with stacked accents
- **WHEN** a holder opens a list that contains an article whose title has many accents on one letter
- **THEN** the article above it looks the same as without this title

### Requirement: Keyboard use
Every link and control SHALL be reachable and usable with a keyboard, in the order in which the page shows them, and show when it has the focus.
The Tab key MUST NOT stop at anything else, such as the hidden fields of a form.

#### Scenario: Edit a title without a pointer
- **WHEN** a holder moves through the page with the Tab key, unfolds the forms of an article, and changes its title
- **THEN** the focus is visible at every step, and the title changes

### Requirement: Structure for assistive technology
Each page SHALL declare its language, name its content in its title and in one first-level heading, and give every form field a label.
The title of a page with a list MUST name the list, what limits it, and the number of the page if there are several.
Each listed article SHALL have its own heading, and a control that is repeated for every article MUST refer to the title of its article.
Whatever the page shows through color or shape, such as the read state, it MUST also state in words.

#### Scenario: Find the right button
- **WHEN** a screen reader reaches the button that marks an article as read
- **THEN** it can announce the title of this article together with the button

#### Scenario: Second page of a search
- **WHEN** a reader opens the second page of a search among the articles with a tag
- **THEN** the title of the page names the list, the searched text, the tag, and the number of the page

### Requirement: Unknown languages
The language of a title, a tag, the name of a link, and a searched text is unknown, so the page MUST declare it as unknown instead of as its own.
Only its `title` element can’t do this for a part of its text.

#### Scenario: German title on an English page
- **WHEN** a screen reader reaches a German title in a list
- **THEN** the page doesn’t declare it as English

### Requirement: Problems announced with the page
If a submission is answered with a message about a problem, on the holder’s page or the page that deletes the collection, the title of this page SHALL begin by saying that nothing was saved, or on the latter that nothing was deleted.
A message about a field MUST be connected with it.
A receipt has no such title, not even if an add-only holder submits a URL that the collection already contains.

#### Scenario: Invalid URL
- **WHEN** a holder submits an addition with an invalid URL
- **THEN** the page title says first that nothing was saved, and the URL field is marked as invalid and refers to the message
