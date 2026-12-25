## MODIFIED Requirements

### Requirement: One page per bearer
Each bearer URL SHALL have exactly one page, derived from the presented grant's own permissions and scope.
Its query SHALL only select which of the articles that the grant permits are listed, and whether the page shows the fixed notice after an addition.
The page MUST offer only the forms that grant permits, and every link and form target MUST be rendered by the server, so a holder never constructs a URL.

#### Scenario: Add-only holder
- **WHEN** a holder whose grant has only AddArticles on the whole collection opens its bearer URL
- **THEN** the page shows the add form and no article, count, or other form

#### Scenario: Owner
- **WHEN** the owner opens the owner URL
- **THEN** the page lists the newest unread articles with their edit and deletion forms, links to the others, and shows the add form

#### Scenario: Grant without usable permissions
- **WHEN** a holder whose grant permits no action available on the page opens its bearer URL
- **THEN** the page shows no article and no form

### Requirement: Bearer URL form
A bearer URL SHALL be the configured public origin followed by `/b/` and the bearer.
Each page and form target MUST have exactly one path form; a trailing slash or extra segment receives the invalid-link response instead of a redirect.
A percent-encoded character counts as the character it stands for.
A GET request for the target of a form SHALL receive the page of the bearer, because browsers keep this address after a rejected submission.
The only query parameters interpreted are the server-generated `added` notice flag, the choice `all` of the list of all articles, and the page number `page`.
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

### Requirement: Server-generated redirects
After a mutation, the interface SHALL redirect to a location that the server generates from the operation, the grant's scope, and the list and page number in the query of the form's target.
It MUST NOT accept a redirect target, such as `goto`, from the request, and nothing else from the request may reach the location besides the presented bearer.
An addition that is not rejected redirects to the first page of the list with the `added` notice flag, and edits redirect to the list and page number.
A deletion does so too, unless it removed the holder’s own grant, in which case it redirects to the public deletion notice.

#### Scenario: Submitted redirect target
- **WHEN** a mutation request includes a field or a query parameter naming an external or arbitrary redirect target
- **THEN** the response does not redirect to that target, and its location does not contain it

#### Scenario: Holder deletes its own article
- **WHEN** a holder whose grant is scoped to one article deletes that article
- **THEN** the response redirects to the deletion notice, which needs no bearer

### Requirement: Response security headers
Every response SHALL disable caching with no-store, send no referrer, disable content-type sniffing, ask crawlers not to index or follow it, and carry a content security policy.
The policy MUST allow no scripts, no styles except the stylesheet of the pages, no other resources, no base URL override, and no framing, and MUST restrict form actions to the same origin.
This includes the server's own responses to malformed requests and uncaught exceptions.

#### Scenario: Inspect response headers
- **WHEN** any page or error response is requested
- **THEN** it carries no-store, no-referrer, nosniff, `X-Robots-Tag: noindex, nofollow`, and the content security policy above

#### Scenario: Another style in a page
- **WHEN** a page contains a style element or attribute other than its stylesheet
- **THEN** the browser does not apply it

#### Scenario: Unsplittable request line
- **WHEN** a client sends a request line that the server cannot split into method, path, and version
- **THEN** the server closes the connection without a response and writes no operator message

#### Scenario: Malformed or oversized headers
- **WHEN** a client sends malformed headers or a header block larger than the server accepts
- **THEN** the error response carries the same headers
