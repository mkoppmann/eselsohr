## ADDED Requirements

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

## MODIFIED Requirements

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
The only query parameters interpreted are the server-generated `added` notice flag, the choice `all` of the list of all articles, the page number `page`, and on the page with the forms for links the identifier `article` of the article to share.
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

### Requirement: Canonical public origin
Absolute links SHALL be constructed from the configured canonical public origin, and links within pages SHALL be root-relative, except the URL of a new link.
The interface MUST NOT derive link origins from the request's Host header or forwarded headers.

#### Scenario: Spoofed Host header
- **WHEN** a request arrives with a Host or forwarded header naming another origin
- **THEN** no link or redirect in the response names that origin

#### Scenario: New link with a spoofed Host header
- **WHEN** a holder requests a link, and the Host header names another origin
- **THEN** the URL of the new link starts with the configured public origin
