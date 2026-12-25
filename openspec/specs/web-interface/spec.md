# web-interface Specification

## Purpose
Defines the browser boundary of Eselsohr: capability navigation with one page per bearer, escaped server-rendered HTML forms without JavaScript, safe methods and redirects, explicit bearer handling, response headers, link construction, and limits on where bearer URLs appear.

## Requirements

### Requirement: Escaped server-rendered HTML without scripts
The web interface SHALL render HTML on the server, escaping all article, title, URL, and other stored or submitted text.
The characters of a title MUST NOT change how the text around it is shown.
Pages MUST work with plain HTML forms and MUST NOT include JavaScript, including third-party scripts.

#### Scenario: Title containing markup
- **WHEN** an article whose title contains `<script>` and quote characters is listed
- **THEN** the page shows the title as text and contains no script element

#### Scenario: Title that reverses the text direction
- **WHEN** an article whose title contains U+202E, alone or after U+2069, is listed
- **THEN** its read state and date are shown from left to right

#### Scenario: Use without scripting
- **WHEN** a holder lists, adds, and edits articles in a browser with JavaScript disabled
- **THEN** every flow completes with plain forms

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

### Requirement: No operation without a capability
Every request SHALL present a well-formed bearer in its path before any operation runs, except requests for the public deletion notice.
Any other request MUST receive the invalid-link response, whatever its method or path, unless its body is rejected first.

#### Scenario: Path without a bearer
- **WHEN** a request names a path that does not start with a bearer segment and is not the deletion notice
- **THEN** it receives the invalid-link response and no collection is opened

#### Scenario: Unknown action under a valid bearer
- **WHEN** a request appends an unknown segment to a valid bearer URL
- **THEN** it receives the invalid-link response and nothing changes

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

### Requirement: Read-only GET and HEAD requests
GET and HEAD requests SHALL NOT change stored state.
A HEAD request MUST receive the status and headers of the matching GET request without a body.

#### Scenario: Prefetching a page
- **WHEN** a browser or proxy repeats any GET or HEAD request of the interface
- **THEN** no article, grant, or collection changes

#### Scenario: HEAD request for a page
- **WHEN** a client sends HEAD for a bearer URL
- **THEN** it receives the status and headers of the GET response and no body

### Requirement: Explicit POST mutations
Every mutation SHALL use an explicit POST route for that operation.
The interface MUST NOT honour method override parameters such as `_method`.

#### Scenario: Method override attempt
- **WHEN** a POST request carries a `_method` field naming another method
- **THEN** the request is handled as the POST route it targets, or rejected, and never as the named method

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

### Requirement: Canonical public origin
Absolute links SHALL be constructed from the configured canonical public origin, and links within pages SHALL be root-relative.
The interface MUST NOT derive link origins from the request's Host header or forwarded headers.

#### Scenario: Spoofed Host header
- **WHEN** a request arrives with a Host or forwarded header naming another origin
- **THEN** no link or redirect in the response names that origin

### Requirement: Explicit bearer credentials
Requests SHALL carry their bearer explicitly in the URL they request.
The interface MUST NOT set or accept ambient authentication cookies.
Authorization MUST depend only on the presented bearer and current stored state, not on the Origin, Referer, or Fetch Metadata headers.

#### Scenario: No credential cookies
- **WHEN** a holder uses any page of the interface
- **THEN** no response sets a cookie, and authorization depends only on the presented bearer

#### Scenario: Form POST with a null Origin
- **WHEN** a browser submits a form of the interface with `Origin: null`, as browsers do under the no-referrer policy
- **THEN** the request is authorized by its bearer alone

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

### Requirement: Storage faults
A denial from the Store SHALL produce the invalid-link response.
Contention SHALL produce 503 with `Retry-After: 1` and a page asking the holder to try again, and corrupt or unavailable storage SHALL produce 500 with the error page.
Corrupt or unavailable storage MUST produce an operator message that names the fault and the collection identifier and never contains the bearer.
Each operator message MUST be a line of its own, also when several requests fail at the same time.

#### Scenario: Busy collection
- **WHEN** another connection holds a collection exclusively for longer than the storage waits, while a holder opens its page
- **THEN** the response is 503 with `Retry-After: 1`, and no operator message is written

#### Scenario: Corrupt collection
- **WHEN** a holder opens a page that contains a corrupt article or is next to one
- **THEN** the response is 500 with the error page, and the operator message names the collection identifier but not the bearer

#### Scenario: Corrupt collections at the same time
- **WHEN** holders open the pages of several corrupt collections at the same time
- **THEN** each operator message is a complete line with the identifier of one of these collections

### Requirement: Request body limit
Request bodies larger than 160 KiB SHALL be rejected before their form fields are decoded.
The rejection MUST change no stored state.
The limit admits every submission whose title and URL are within their validation limits.

#### Scenario: Oversized body
- **WHEN** a holder submits a form with a body larger than 160 KiB
- **THEN** the request is rejected and nothing changes

#### Scenario: Longest valid input
- **WHEN** a holder submits a title and URL at their input limits, made of four-byte characters
- **THEN** the body is accepted for validation

### Requirement: Complete form bodies
A form SHALL be processed only when a body of the declared length arrived.
A body of undeclared length MUST receive 411, and a body that is shorter than declared MUST change no stored state.
Bytes beyond the declared length are ignored, so a form that declares too little is processed up to that length.
Only `&` separates the fields of a form, so a raw semicolon belongs to its value.

#### Scenario: Chunked form
- **WHEN** a client submits a form with chunked transfer encoding, complete or cut off
- **THEN** the response is 411, and nothing changes

#### Scenario: Form cut off before its declared length
- **WHEN** the body of a form ends before the declared length
- **THEN** nothing changes, and the client receives 400 or no response

#### Scenario: Semicolon in a value
- **WHEN** a client submits a title that contains a semicolon without percent-encoding it
- **THEN** the whole title is stored

### Requirement: One request per connection
The server SHALL close the connection after its first response and MUST NOT answer anything that follows on it.
A reverse proxy could otherwise send the requests of several holders over one connection, and if it and the server disagreed on where a request ends, a part of one holder’s request would become the start of the next one.

#### Scenario: Two requests on one connection
- **WHEN** a proxy sends another request on the connection of a request, whatever its method, path, or body
- **THEN** only the first request receives a response, and the server closes the connection

#### Scenario: Two declared lengths
- **WHEN** a request declares two different body lengths, or a body length together with chunked transfer encoding
- **THEN** the response is 400

### Requirement: Bearer URLs kept out of logs and errors
Bearer URLs and secrets MUST NOT appear in application logs, analytics, or exception messages, including on error paths.
The application SHALL keep no request access log, and its operator messages on standard error MUST NOT contain request lines or paths.
Proxy access logs need the same redaction contract, which the operator configures; browser history and copies made by the holder remain outside the application's control.

#### Scenario: Failing request with a bearer
- **WHEN** a request with a valid or malformed bearer fails with a storage fault or an unexpected exception
- **THEN** neither the logs nor the response contain the bearer

#### Scenario: Malformed request line with a bearer
- **WHEN** a client sends a malformed request line containing a bearer URL
- **THEN** the operator messages do not contain the bearer

### Requirement: HTTPS for deployed bearer URLs
Bearer URLs for a deployed instance SHALL use HTTPS.
The application MUST refuse to start with a plain HTTP public origin unless its host is loopback.
TLS termination, HTTP/2, and HSTS belong to the reverse proxy, which the operator configures; the application speaks no HTTP/2 itself and trusts no forwarded header.

#### Scenario: Deployed instance
- **WHEN** the operator configures a public origin with plain HTTP and a non-loopback host
- **THEN** the application does not start

#### Scenario: Local development
- **WHEN** a developer configures `http://localhost:6979` as the public origin
- **THEN** the application starts and shows HTTP links to that origin

#### Scenario: HTTP/2 without a proxy
- **WHEN** a client opens an HTTP/2 connection to the application
- **THEN** it receives an HTTP/1.1 error, and no operator message is written

### Requirement: One response for invalid bearers
A request with a malformed, oversized, unknown, expired, or revoked bearer MUST NOT create a file and SHALL receive the invalid-link response, whether or not the named collection exists.
This also holds while another connection writes to the collection, because a submission checks its grant before it starts to write.
If a storage fault prevents checking the bearer, the response is that of the fault instead, and a body or form field that is rejected before the check receives the response for this error.
A fault tells anyone who knows a collection identifier that the collection exists, which is accepted because identifiers are random and grant nothing.

#### Scenario: Malformed bearer
- **WHEN** a request presents a malformed or oversized bearer
- **THEN** it is rejected before any collection is opened and no file is created

#### Scenario: Unknown collection, unknown secret, and expired grant
- **WHEN** one request names a collection that does not exist, another presents a wrong secret for an existing collection, and a third presents an expired or revoked bearer
- **THEN** all three receive the same response

#### Scenario: Unknown secret for a busy collection
- **WHEN** a request presents an unknown secret for a collection that another connection holds exclusively for longer than the storage waits
- **THEN** it receives the response of a busy collection, as the holder of a valid bearer does
