# Spec delta: web-interface

## MODIFIED Requirements

### Requirement: Escaped server-rendered HTML without scripts
The web interface SHALL render HTML on the server, escaping all article, title, tag, URL, and other stored or submitted text.
The characters of a title or a tag MUST NOT change how the text around it is shown.
Pages MUST work with plain HTML forms and MUST NOT include JavaScript, including third-party scripts.

#### Scenario: Title containing markup
- **WHEN** an article whose title contains `<script>` and quote characters is listed
- **THEN** the page shows the title as text and contains no script element

#### Scenario: Tag containing markup
- **WHEN** an article with a tag that contains `<script>` and quote characters is listed
- **THEN** the page shows the tag as text and contains no script element

#### Scenario: Title that reverses the text direction
- **WHEN** an article whose title contains U+202E, alone or after U+2069, is listed
- **THEN** its read state and date are shown from left to right

#### Scenario: Tag that reverses the text direction
- **WHEN** an article with several tags, of which one contains U+202E, alone or after U+2069, is listed
- **THEN** the tags are shown from left to right in their order

#### Scenario: Letters with many accents
- **WHEN** an article whose title and tag have dozens of accents on one letter is listed
- **THEN** no accent covers another line of text

#### Scenario: Use without scripting
- **WHEN** a holder lists, adds, and edits articles in a browser with JavaScript disabled
- **THEN** every flow completes with plain forms

### Requirement: Request body limit
Request bodies larger than 160 KiB SHALL be rejected before their form fields are decoded.
The rejection MUST change no stored state.
The limit admits every submission whose title, URL, and tags are within their validation limits.

#### Scenario: Oversized body
- **WHEN** a holder submits a form with a body larger than 160 KiB
- **THEN** the request is rejected and nothing changes

#### Scenario: Longest valid input
- **WHEN** a holder submits a title with a URL or with tags at their input limits, made of four-byte characters
- **THEN** the body is accepted for validation
