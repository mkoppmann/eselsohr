## ADDED Requirements

### Requirement: Requests for links
A request for a link SHALL name the permissions of the new link, its scope, and its lifetime explicitly, and MAY contain a name; one without a visible character counts as none.
Several permissions can share one field, separated by spaces, because one control of a form can stand for all of them.
If the scope or the lifetime is missing, repeated, or malformed, a permission is unknown, or the name is malformed or repeated, the request receives the response of an undecodable form and stores nothing, instead of a default that could give the link more than the holder chose.
A request without permissions is valid, and its link permits nothing.
The response to a successful request SHALL be the only one that contains the new URL, and it also shows the deadline of the link.
If the article of the new link no longer exists, or the collection has no place for another link, the response is 409 with the holder’s page and a message with this reason.

#### Scenario: New link
- **WHEN** a holder requests a link within the limits of its own
- **THEN** the response shows the URL of the new link and its deadline, and this URL opens the page of the new grant

#### Scenario: Missing or repeated scope
- **WHEN** a request for a link has no scope, or both the collection and an article as its scope
- **THEN** the response is 400, and no link is stored

#### Scenario: Request beyond the presenting link
- **WHEN** a holder requests a link with a permission that its own lacks
- **THEN** it receives the invalid-link response

#### Scenario: Collection without a place for a link
- **WHEN** a holder requests a link in a collection that has reached the limit of links
- **THEN** the response is 409 with the holder’s page, whose title says that nothing was saved, and whose message says why

#### Scenario: Reopened address
- **WHEN** a holder opens the address that its browser shows after issuing a link, for example from its history
- **THEN** it receives its own page without the new URL, and no other link is issued

## MODIFIED Requirements

### Requirement: Bearer URL form
A bearer URL SHALL be the configured public origin followed by `/b/` and the bearer.
Each page and form target MUST have exactly one path form; a trailing slash or extra segment receives the invalid-link response instead of a redirect.
A percent-encoded character counts as the character it stands for.
A GET request for the target of a form SHALL receive the page of the bearer, because browsers keep this address if the response to the submission is no redirect.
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
After a mutation other than issuing a link, the interface SHALL redirect to a location that the server generates from the operation, the grant's scope, and the list and page number in the query of the form's target.
It MUST NOT accept a redirect target, such as `goto`, from the request, and nothing else from the request may reach the location besides the presented bearer.
An addition that is not rejected redirects to the first page of the list with the `added` notice flag, and edits redirect to the list and page number.
A deletion does so too, unless it removed the holder’s own grant, in which case it redirects to the public deletion notice.
A request that issues a link is answered with its URL instead, because a redirect would need the secret in its address or in storage.

#### Scenario: Submitted redirect target
- **WHEN** a mutation request includes a field or a query parameter naming an external or arbitrary redirect target
- **THEN** the response does not redirect to that target, and its location does not contain it

#### Scenario: Holder deletes its own article
- **WHEN** a holder whose grant is scoped to one article deletes that article
- **THEN** the response redirects to the deletion notice, which needs no bearer

### Requirement: Canonical public origin
Absolute links SHALL be constructed from the configured canonical public origin, and links within pages SHALL be root-relative, except the URL of a new link.
The interface MUST NOT derive link origins from the request's Host header or forwarded headers.

#### Scenario: Spoofed Host header
- **WHEN** a request arrives with a Host or forwarded header naming another origin
- **THEN** no link or redirect in the response names that origin

#### Scenario: New link with a spoofed Host header
- **WHEN** a holder requests a link, and the Host header names another origin
- **THEN** the URL of the new link starts with the configured public origin
