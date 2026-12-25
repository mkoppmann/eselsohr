# Spec delta: web-interface

## MODIFIED Requirements

### Requirement: Escaped server-rendered HTML without scripts
The web interface SHALL render HTML on the server, escaping all article, title, tag, URL, and other stored or submitted text.
The characters of a title, a tag, or a searched text MUST NOT change how the text around it is shown.
Nothing can prevent this in the title of a page, so there the searched text and the tag SHALL follow everything except the name of the application.
Pages MUST work with plain HTML forms and MUST NOT include JavaScript, including third-party scripts.

#### Scenario: Title containing markup
- **WHEN** an article whose title contains `<script>` and quote characters is listed
- **THEN** the page shows the title as text and contains no script element

#### Scenario: Tag containing markup
- **WHEN** an article with a tag that contains `<script>` and quote characters is listed
- **THEN** the page shows the tag as text and contains no script element

#### Scenario: Searched text containing markup
- **WHEN** a holder searches for `"><script>`
- **THEN** the field, the message about the search, and the title of the page show it as text, and the page contains no script element

#### Scenario: Title that reverses the text direction
- **WHEN** an article whose title contains U+202E, alone or after U+2069, is listed
- **THEN** its read state and date are shown from left to right

#### Scenario: Tag that reverses the text direction
- **WHEN** an article with several tags, of which one contains U+202E, alone or after U+2069, is listed
- **THEN** the tags are shown from left to right in their order

#### Scenario: Searched text that reverses the text direction
- **WHEN** a holder searches for a text that contains U+202E, alone or after U+2069
- **THEN** the rest of the message about the search is shown from left to right

#### Scenario: Letters with many accents
- **WHEN** an article whose title and tag have dozens of accents on one letter is listed
- **THEN** no accent covers another line of text

#### Scenario: Use without scripting
- **WHEN** a holder lists, adds, and edits articles in a browser with JavaScript disabled
- **THEN** every flow completes with plain forms

### Requirement: Bearer URL form
A bearer URL SHALL be the configured public origin followed by `/b/` and the bearer.
Each page and form target MUST have exactly one path form; a trailing slash or extra segment receives the invalid-link response instead of a redirect.
A percent-encoded character counts as the character it stands for.
A GET request for the target of a form SHALL receive the page that stands at this address if the grant permits this page, and otherwise the holder’s page, because browsers keep this address if the response to the submission is no redirect.
The only query parameters interpreted are the server-generated `added` notice flag, the choice `all` of the list of all articles, the tag `tag` and the text `search` that limit a list, the page number `page`, and on the page with the forms for links the identifier `article` of the article to share.
Other query parameters are ignored, and no query leads to an error.

#### Scenario: Trailing slash
- **WHEN** a request appends a slash to a valid bearer URL
- **THEN** it receives the invalid-link response and no `Location` header contains the bearer

#### Scenario: Address of a rejected submission
- **WHEN** a holder opens the address that its browser shows after a rejected submission, for example from a bookmark
- **THEN** it receives its page, and nothing changes

#### Scenario: Appended tracking parameter
- **WHEN** a holder opens a valid bearer URL with an unrelated query parameter appended
- **THEN** the page is the same as without the parameter

#### Scenario: Malformed page number
- **WHEN** a holder opens a valid bearer URL whose page number is negative, larger than any page, or not a number
- **THEN** it receives a page of its list with status 200

#### Scenario: Malformed limit
- **WHEN** a holder opens a valid bearer URL whose tag is too long or whose searched text shows nothing
- **THEN** it receives the page of its list without this limit with status 200

### Requirement: Server-generated redirects
After a mutation other than issuing a link, the interface SHALL redirect to a location that the server generates from the operation, the grant's scope, and the list, its limits, and the page number in the query of the form's target.
It MUST NOT accept a redirect target, such as `goto`, from the request, and nothing else from the request may reach the location besides the presented bearer.
A tag or a searched text that limits the list MUST reach it only in its normalized form and percent-encoded.
An addition that is not rejected redirects to the first page of the list, without limits and with the `added` notice flag, and edits redirect to the list, its limits, and the page number.
A deletion does so too, unless it removed the holder’s own grant, in which case it redirects to the public notice about the deleted article or collection.
A revocation redirects to the submitted page of the list of issued links.
A request that issues a link is answered with its URL instead, because a redirect would need the secret in its address or in storage.

#### Scenario: Submitted redirect target
- **WHEN** a mutation request includes a field or a query parameter naming an external or arbitrary redirect target
- **THEN** the response does not redirect to that target, and its location does not contain it

#### Scenario: Holder deletes its own article
- **WHEN** a holder whose grant is scoped to one article deletes that article
- **THEN** the response redirects to the notice about an article, which needs no bearer

#### Scenario: Owner deletes the collection
- **WHEN** the owner deletes the collection
- **THEN** the response redirects to the notice about a collection, whose address and text contain nothing from the request

#### Scenario: Tag with characters that have a meaning in addresses
- **WHEN** a holder edits an article in the list of the tag `c++ & co#1`
- **THEN** the response redirects to the list of this tag, and its location contains no parameter besides those of the list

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
