# web-interface Specification

## Purpose
Defines the browser boundary of Eselsohr: capability navigation with one page per bearer, escaped server-rendered HTML forms without JavaScript, safe methods and redirects, explicit bearer handling, response headers, link construction, and limits on where bearer URLs appear.

## Requirements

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

### Requirement: One page per bearer
Each bearer URL SHALL have exactly one page, derived from the presented grant's own permissions and scope.
Only three parts have pages of their own, each for the holders who can use it: the forms for links, which stand at their target, the list of issued links, and the form that deletes the collection.
The query SHALL only select which of the articles that the grant permits are listed or shared, which page of the issued links is shown, and whether the page shows the fixed notice after an addition.
The pages MUST offer only the forms that the grant permits, and every link and form target MUST be rendered by the server, so a holder never constructs a URL.

#### Scenario: Add-only holder
- **WHEN** a holder whose grant has only AddArticles on the whole collection opens its bearer URL
- **THEN** the page shows the add form and no article, count, or other form

#### Scenario: Owner
- **WHEN** the owner opens the owner URL
- **THEN** the page lists the newest unread articles with their edit and deletion forms, links to the others, to the list of issued links, and to the page that deletes the collection, and shows the add form and the buttons for sharing

#### Scenario: Grant without usable permissions
- **WHEN** a holder whose grant permits no action available on the page opens its bearer URL
- **THEN** the page shows no article and no form

### Requirement: No operation without a capability
Every request SHALL present a well-formed bearer in its path before any operation runs, except requests for the public notices after the deletion of an article or a collection.
Any other request MUST receive the invalid-link response, whatever its method or path, unless its body is rejected first.

#### Scenario: Path without a bearer
- **WHEN** a request names a path that does not start with a bearer segment and is not that of a deletion notice
- **THEN** it receives the invalid-link response and no collection is opened

#### Scenario: Unknown action under a valid bearer
- **WHEN** a request appends an unknown segment to a valid bearer URL
- **THEN** it receives the invalid-link response and nothing changes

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

### Requirement: Canonical public origin
Absolute links SHALL be constructed from the configured canonical public origin, and links within pages SHALL be root-relative, except the URL of a new link.
The interface MUST NOT derive link origins from the request's Host header or forwarded headers.

#### Scenario: Spoofed Host header
- **WHEN** a request arrives with a Host or forwarded header naming another origin
- **THEN** no link or redirect in the response names that origin

#### Scenario: New link with a spoofed Host header
- **WHEN** a holder requests a link, and the Host header names another origin
- **THEN** the URL of the new link starts with the configured public origin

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
The limit admits every submission whose title, URL, and tags are within their validation limits.

#### Scenario: Oversized body
- **WHEN** a holder submits a form with a body larger than 160 KiB
- **THEN** the request is rejected and nothing changes

#### Scenario: Longest valid input
- **WHEN** a holder submits a title with a URL or with tags at their input limits, made of four-byte characters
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

### Requirement: Requests for links
A request for a link SHALL name the permissions of the new link, its scope, and its lifetime explicitly, and MAY contain a name; one without a visible character counts as none.
Several permissions can share one field, separated by spaces, because one control of a form can stand for all of them.
If the scope or the lifetime is missing, repeated, or malformed, a permission is unknown, or the name is malformed or repeated, the request receives the response of an undecodable form and stores nothing, instead of a default that could give the link more than the holder chose.
A request without permissions is valid, and its link permits nothing.
The response to a successful request SHALL be the only one that contains the new URL.
It also shows the scope, the deadline, and the name of the link, and in the words of the form what the link permits, so that the holder can check them before passing it on.
If the article of the new link no longer exists, or the collection has no place for another link, the response is 409 with the holder’s page and a message with this reason, which for the second one also says that revoking other links makes room.

#### Scenario: New link
- **WHEN** a holder requests a link within the limits of its own
- **THEN** the response shows the URL of the new link, its permissions, scope, and deadline, and this URL opens the page of the new grant

#### Scenario: Link that permits nothing
- **WHEN** a holder requests a link without permissions, or only with some that allow nothing together, such as adding to one article, changing titles without ReadArticles, or managing further links
- **THEN** the response says that whoever has the link can do nothing with it

#### Scenario: Missing or repeated scope
- **WHEN** a request for a link has no scope, or both the collection and an article as its scope
- **THEN** the response is 400, and no link is stored

#### Scenario: Request beyond the presenting link
- **WHEN** a holder requests a link with a permission that its own lacks, or below a link that can do nothing itself
- **THEN** it receives the invalid-link response

#### Scenario: Collection without a place for a link
- **WHEN** a holder requests a link in a collection that has reached the limit of links
- **THEN** the response is 409 with the holder’s page, whose title says that nothing was saved, and whose message says why

#### Scenario: Reopened address
- **WHEN** a holder opens the address that its browser shows after issuing a link, for example from its history
- **THEN** it receives the page with the forms for links without the new URL, and no other link is issued

### Requirement: Page with the forms for links
A holder who can issue a link that allows something SHALL find a button on its page that opens the form for a link to its whole scope, and in the list of a collection a button at each article for a link to this article.
The exception is a holder with DeleteArticles, but neither ReadArticles nor AddArticles, on the whole collection, because its page shows no article to share.
The page with this form SHALL say that the link works for everyone who has it, and its heading whether it is about the collection or one article.
It offers only permissions that a link of this scope could use, each in words that say what the holder of the new link can do, and lets the holder choose a lifetime and a name.
If the holder’s own link expires, the page also says when, because the new link can’t outlive it.
For the collection, the owner SHALL get a second form for a link to one of the owner’s devices.
Both start with the defaults that the [link-sharing spec](../link-sharing/spec.md) sets, and the page MUST show each of them.

If the address names an article that no longer exists, or contains a malformed identifier, the page has no form, instead of one for the collection, which would share more than the holder chose.
Without ReadArticles, a holder gets the form without the title of the article, whether it exists or not.
The page leads back to the place in the list from which the holder came.

#### Scenario: Share one article
- **WHEN** a holder opens the form from the button at an article and submits it
- **THEN** the new link shows only this article, and the way back leads to its place in the list

#### Scenario: Own link that expires first
- **WHEN** a holder whose own link expires in three days submits the form with seven days
- **THEN** the form said when the own link expires, and the new link expires at the same time

#### Scenario: Holder who can’t pass on everything
- **WHEN** a holder without ReadArticles opens the form
- **THEN** the form offers no permission that needs reading too, such as changing titles

#### Scenario: Holder who can’t issue links
- **WHEN** a holder without Delegate, or with a link at the last depth or one that can do nothing, opens the address of the page with the forms
- **THEN** it receives its own page, which has no button for sharing

#### Scenario: Article deleted in the meantime
- **WHEN** a holder opens the form for an article that has been deleted, or an address whose identifier is damaged
- **THEN** the page says that the article no longer exists and has no form

### Requirement: Page of issued links
The page at `/b/<bearer>/links` SHALL list the links below the presented one, 50 at a time and each before those issued below it, and show the last page for every number beyond it.
A holder who can share something and inspect links finds it through a link on its own page, and a holder who can’t inspect links receives its own page at this address.
The entries describe what a link permits and when it expires in the words of the page that showed the new link.
Each entry names the link below which it was issued, unless this is the presented one, and refers to the entry of this link, also on another page.
It also says how many links depend on it, because these end no later.

#### Scenario: Parent on another page
- **WHEN** a holder follows the reference of a link on the second page to one that the first page lists
- **THEN** the browser shows the first page at the entry of this link

#### Scenario: Holder that can’t inspect links
- **WHEN** a holder without InspectLinks, or with a link that can have none below it, opens the address of the list
- **THEN** it receives its own page, which has no link to this address

#### Scenario: Number after the last page
- **WHEN** a holder opens the third page of a list of 60 links
- **THEN** it receives the second one with status 200

### Requirement: Revocation form
The page of issued links SHALL offer a holder with RevokeLinks a form at each entry, which says how many links end and asks for a confirmation in the browser.
Links that another holder creates below the revoked one after the page was shown end too, although this number lacks them.
After a revocation, the browser continues at the next link that remains, or at the previous one if there is none.
The page MUST say that a revocation can’t take back what someone has already read or copied.
A submission without exactly one well-formed identifier receives the response of an undecodable form, and one for any grant that is not below the presented one the invalid-link response.
The response to a missing link is the same as to one that was revoked.

#### Scenario: Link with others below it
- **WHEN** a holder opens the form of a link with three links below it
- **THEN** the form says that these three end as well

#### Scenario: Second submission
- **WHEN** a holder submits the same revocation again
- **THEN** it receives the same redirect, and nothing changes

#### Scenario: Holder without RevokeLinks
- **WHEN** a holder without RevokeLinks submits a revocation
- **THEN** it receives the invalid-link response, whether the link exists or not
